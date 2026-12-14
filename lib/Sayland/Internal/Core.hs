{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE TypeFamilyDependencies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_HADDOCK not-home #-}

-- | Description : Internals of Sayland.Core.
module Sayland.Internal.Core (module Sayland.Internal.Core) where

import Control.Concurrent (forkIO)
import Control.Exception hiding (TypeError, throwIO)
import Control.Monad
import Control.Monad.Reader
import Data.Binary
import Data.ByteString qualified as BS
import Data.Coerce
import Data.Foldable (for_)
import Data.Function
import Data.Functor
import Data.Kind
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Typeable
import GHC.Records (HasField)
import GHC.TypeError (ErrorMessage (..), TypeError)
import Network.Socket (Socket, close)
import Sayland.Internal.Cloexec (dupCloexec)
import Sayland.Internal.Log
import Sayland.Internal.Prelude
import Sayland.Wire
import System.IO.Error (isResourceVanishedError)
import System.Posix.IO (closeFd)

-- | Type representing an `objectID` of a certain object.
newtype TObjectID (a :: Type) = TObjectID AnyObjectID deriving newtype (Show, Eq, Ord)

type role TObjectID phantom

-- | A reference to an object, which, unlike its t'TObjectID', does not find a later object given the same ID.
-- An object's @ref@ is one, and so are the object arguments of messages. Read it with `Sayland.Object.readObjRef`.
-- A message to or naming an object that is gone is not sent (see t'DestroyedObject').
data ObjRef (a :: Type) = ObjRef
  { refID :: TObjectID a
  , generation :: Word64
  -- ^ Which object registered with the ID it refers to.
  }
  deriving stock (Eq, Ord)

type role ObjRef phantom

instance Show (ObjRef a) where
  show ref = show ref.refID

-- | The generation of no object. A received message naming an object that does not exist gives a reference with it.
deadGeneration :: Word64
deadGeneration = 0

-- | Internal class for converting shit to a rawObjectID.
class ToObjectID o where
  -- | The ID of an object, or of a t'TObjectID'.
  toObjectID :: o -> AnyObjectID

instance ToObjectID (TObjectID a) where
  toObjectID = coerce

instance ToObjectID (ObjRef a) where
  toObjectID = toObjectID . (.refID)

instance ToObjectID AnyObjectID where
  toObjectID = id

-- forces UndecidableInstances and OVERLAPPABLE x_x
instance {-# OVERLAPPABLE #-} (Object o) => ToObjectID o where
  toObjectID o = toObjectID o.ref

-- | The Wayland monad. Allows easy access to the Wayland environment state without threading repetitive arguments.
type Wayland p = ReaderT (WaylandEnv p) IO

-- | Type representing global names which are numbers.
-- Created in order to prevent mixups between object ids and global names.
newtype GlobalName = GlobalName Word32
  deriving newtype (Show, Eq, Ord, Num, Enum)

-- | An object of an interface a compositor advertises as a global, which clients bind with @wl_registry.bind@.
class (Object o) => Global o where
  -- | Construct the object bound to this ID. The default suits objects whose only field is @ref@.
  global :: ObjRef (IfaceOf o) -> IO o
  default global :: (Coercible (ObjRef (IfaceOf o)) o) => ObjRef (IfaceOf o) -> IO o
  global = pure . coerce

-- | Interfaces that all have an object implementing them as a `Global`.
class Globals (is :: [Type]) where
  globalEntries :: ProtocolTable

instance Globals '[] where
  globalEntries = []

instance (Global o, IfaceOf o ~ i, Globals is) => Globals (i : is) where
  globalEntries = (getInterfaceName (Proxy @i), entry) : globalEntries @is
    where
      entry =
        InterfaceEntry
          { version = getInterfaceVersion (Proxy @i)
          , construct = fmap SomeObject . global @o . coerce
          }

-- | The t'ProtocolTable' of a list of interfaces, like the generated @Globals_wayland@.
-- It only compiles if all of them are implemented. Leave out the ones that are not using `Without`.
--
-- > globalTable Globals_fifo_v1
-- > globalTable (Globals_wayland `Without` Wl_shell)
globalTable :: forall (is :: [Type]) -> (Globals is) => ProtocolTable
globalTable is = globalEntries @is

-- | A list of interfaces without the given one, which has to be in it.
type family Without (is :: [Type]) (x :: Type) :: [Type] where
  Without '[] x = TypeError (Text "Cannot leave out " :<>: ShowType x :<>: Text ", it is not in the list of globals.")
  Without (x : is) x = is
  Without (i : is) x = i : Without is x

-- | Incoming message to Client/Server's object
type Incoming :: Perspective -> Type -> Type

-- | Incoming message to Client/Server's object
type Outgoing :: Perspective -> Type -> Type

-- | Defines the relation of incoming messages to a client and server
type family Incoming (p :: Perspective) (i :: Type) where
  Incoming Client i = Event i -- Clients receive events.
  Incoming Server i = Request i -- Servers receive requests.

-- | Defines the relation of outgoing messages to a client and server.
type family Outgoing p i where
  Outgoing Client i = Request i -- Clients send requests.
  Outgoing Server i = Event i -- Servers send events.

-- | An object of an interface, i.e. the implementation of an interface and the state it keeps.
-- The interface is generated from the protocol, the object is written by hand.
class (Interface (IfaceOf o), Typeable o, HasField "ref" o (ObjRef (IfaceOf o))) => Object o where
  -- | The interface this object implements. Every interface has at most one object type.
  type IfaceOf o = (r :: Type) | r -> o

  -- | Effect of a request on local state. Returns the messages it wants to send in t`Outbox`. Runs on the sender and the receiver.
  onRequest :: o -> Request (IfaceOf o) -> Wayland p Outbox

  -- | Effect of an event on local state. Returns the  messages it wants to send in t`Outbox`. Runs on the sender and the receiver.
  onEvent :: o -> Event (IfaceOf o) -> Wayland p Outbox

-- | Resolves which handler a message reaches, given the perspective it arrives from.
class KnownPerspective (p :: Perspective) where
  -- | Route an incoming message to 'onEvent' on a client, 'onRequest' on a server.
  applyIncoming :: (Object o) => o -> Incoming p (IfaceOf o) -> Wayland p Outbox

  -- | Route an outgoing message to 'onRequest' on a client, 'onEvent' on a server.
  applyOutgoing :: (Object o) => o -> Outgoing p (IfaceOf o) -> Wayland p Outbox

  -- | Typeclass bs. Bring the 'Message' instance of the messages this side receives for @o@ into scope.
  withIncoming :: (Object o) => o -> ((Message (Incoming p (IfaceOf o))) => Wayland p r) -> Wayland p r

  -- | An ID this side allocated, as an `AnyObjectID`.
  toAnyObjectID :: ObjectID p -> AnyObjectID

  -- | The first ID this side allocates for a new object.
  firstObjectID :: ObjectID p

instance KnownPerspective Client where
  applyIncoming = onEvent
  applyOutgoing = onRequest
  withIncoming _ k = k -- Incoming Client i = Event i, Message via Interface
  toAnyObjectID = FromClient
  firstObjectID = mkObjectID @Client @2 -- 1 is always wl_display.

instance KnownPerspective Server where
  applyIncoming = onRequest
  applyOutgoing = onEvent
  withIncoming _ k = k -- Incoming Server i = Request i, Message via Interface
  toAnyObjectID = FromServer
  firstObjectID = mkObjectID @Server @0xff000000

type role EventHandler nominal

-- | EventHandlers, called whenever an event is received.
data EventHandler p where
  -- | Event Handler that fires before the implemented handling of an event
  HandleBefore :: (Typeable m, Message m) => (AnyObjectID -> m -> Wayland p ()) -> EventHandler p
  -- | Event Handler that fires after the implemented handling of an event
  HandleAfter :: (Typeable m, Message m) => (AnyObjectID -> m -> Wayland p ()) -> EventHandler p

type role ObjectHandler nominal

-- | A handler for the messages one object gets. See `Sayland.Object.addObjectHandler`.
data ObjectHandler p where
  ObjectHandler :: (Typeable m) => (m -> Wayland p ()) -> ObjectHandler p

type role EventLabel nominal representational

-- | The event of interface @i@ that a label names, given a handler @f@ taking its arguments:
-- @#configure :: EventLabel Zwlr_layer_surface_v1 (Word32 -> Word32 -> Word32 -> Wayland Client ())@.
-- It gives the handler applied to an event, if the event is that one. See `Sayland.Object.addObjectHandler`.
newtype EventLabel i f = EventLabel (f -> Event i -> Maybe (Wayland Client ()))

-- | Class defining an Interface as a named collection of events and requests.
-- Generated from the protocol, for an empty type named after the interface, like @Wl_surface@.
-- This does not include implementations of events and requests which are supplied by `Object`.
class
  ( Message (Event a)
  , Message (Request a)
  , Typeable a
  ) =>
  Interface (a :: Type)
  where
  -- | The events of the interface, sent by the server.
  type Event a = r | r -> a

  -- | The requests of the interface, sent by the client.
  type Request a = r | r -> a

  getInterfaceVersion :: Proxy a -> Word32
  getInterfaceName :: Proxy a -> WlText

-- | The ordered messages a handler wants to send. FIFO ordering.
-- What ran the handler ends up sending the messages (see `sendOutbox`).
-- This is done to prevent messages being sent inside a handler, just to then have it report a violation after having already sent something.
-- It also allows callers of handlers to respond to state changes before a peer, preventing races.
-- The type is kept abstract in case a list structure here is inefficient. Handlers are a hot path since they run on all messages.
newtype Outbox = Outbox [Queued]
  deriving newtype (Semigroup, Monoid)

-- | Some message to be sent to an object.
data Queued where
  Queued :: (Message m) => ObjRef () -> m -> Queued
  -- | An object a message destroys, removed once the messages are queued. See `Sayland.Object.dropObject`.
  Dropped :: ObjRef () -> Queued

-- | A message encoded for the wire, waiting in the send queue for the writer thread.
data Encoded = Encoded
  { target :: AnyObjectID
  , opcode :: Word16
  , body :: BS.ByteString
  , fds :: [Fd]
  -- ^ Duplicates of the message's file descriptors, so the sender can close its own once the message is queued.
  -- The writer thread closes them once they are sent.
  , shown :: String
  -- ^ The message as the debug log shows it.
  }

-- | Whether the writer thread of a connection takes messages.
data Sending
  = -- | Nothing was queued yet, so there is no writer thread yet. Queuing the first message starts it.
    Idle
  | -- | It sends what is queued.
    Open
  | -- | It sends what is queued, then stops. Nothing more can be queued.
    Closing
  | -- | It stopped: the connection was closed, or a send failed. Nothing more can be queued.
    Stopped

-- | Existential type for holding different objects in one structure.
data SomeObject where
  SomeObject :: (Object i) => i -> SomeObject

-- | The events or the requests of an interface, which go over the wire.
class (Typeable m) => Message m where
  -- | Which side sends the message.
  sender :: m -> Perspective

  -- | Get the message with this opcode.
  getMessage :: Resolver -> Word16 -> WireGet (Either MessageError m)

  -- | The references of the message's object arguments.
  messageRefs :: m -> [ObjRef ()]

  -- | Put the message's arguments.
  putMessage :: m -> WirePut ()

  -- | The opcode of the message.
  getOpcode :: m -> Word16

  -- | Show the message as sent to the given object, for logs.
  showMessage :: AnyObjectID -> m -> String

-- | What decoding a message body can get wrong.
-- Wraps the errors of the wire getters and adds protocol based errors.
data MessageError
  = -- | The interface has no message with this opcode.
    UnknownOpcode Word16
  | -- | The args the protocol declares need more bytes than the body has.
    BodyTooShort NotEnoughBytes
  | -- | The body has bytes after the args the protocol declares.
    TrailingBytes
  | -- | The protocol declares an fd but none was received.
    MissingFd
  | -- | Wraps `getWlString`'s error.
    InvalidString StringError
  | -- | Wraps `getWlNewId`'s error.
    InvalidNewId NewIdError
  | -- | Wraps `getObjectID`'s error. Null where the protocol does not mark @allow-null@.
    InvalidObjectID ObjectIDError
  | -- | A string the protocol does not mark @allow-null@ was null.
    NullString
  | -- | Not a value of the enum that the protocol declares for the argument.
    UnknownEnumValue Word32
  | -- | An object argument names no object of the interface the protocol declares.
    UnknownObject AnyObjectID
  deriving stock (Show, Eq)

instance Exception MessageError

-- | Decode a message body, which must end after the message's args. Returns the file descriptors it did not take.
runGetMessage :: (Message m) => Resolver -> Word16 -> [Fd] -> BS.ByteString -> Either MessageError (m, [Fd])
runGetMessage resolver opcode fds body = case runWireGet (getMessage resolver opcode) fds body of
  (Left err, _, _) -> Left err
  (Right message, rest, leftover)
    | BS.null rest -> Right (message, leftover)
    | otherwise -> Left TrailingBytes

-- | Function type for turning the bare object IDs in a received message into `ObjRef`s.
newtype Resolver = Resolver (forall i. (Typeable i) => TObjectID i -> Either MessageError (ObjRef i))

-- | Turn the object IDs of a received message into references.
-- An ID naming no object of the expected interface is an error on a server.
-- On the client, the client gets a reference to nothing, as it can get events that include objects it destroyed.
resolverOf :: Perspective -> Map AnyObjectID (Word64, SomeObject) -> Resolver
resolverOf me objects = Resolver resolve
  where
    resolve :: forall i. (Typeable i) => TObjectID i -> Either MessageError (ObjRef i)
    resolve oid = case generationOf oid of
      Just generation -> Right $ ObjRef oid generation
      Nothing
        | me == Server -> Left . UnknownObject $ toObjectID oid
        | otherwise -> Right $ ObjRef oid deadGeneration

    -- The generation of the object with the ID, if it has the interface the ID names.
    generationOf :: forall i. (Typeable i) => TObjectID i -> Maybe Word64
    generationOf oid = do
      (generation, SomeObject (_ :: o)) <- Map.lookup (toObjectID oid) objects
      Refl <- eqT @(IfaceOf o) @i
      pure generation

-- | Everything needed to advertise and construct one interface.
data InterfaceEntry = InterfaceEntry
  { version :: Word32
  , construct :: ObjRef () -> IO SomeObject
  }

-- | The interfaces of a protocol by name. Each protocol module has one, like @waylandTable@.
-- Combine them with '<>'.
type ProtocolTable = [(WlText, InterfaceEntry)]

type role WaylandEnv nominal

-- | What the Wayland monad runs in: this side of one connection. On a server, also the server and which client it is.
data WaylandEnv (p :: Perspective) where
  ClientEnv :: ConnectionEnv Client -> WaylandEnv Client
  ClientServerEnv :: ServerEnv -> ConnectionEnv Server -> ClientID -> WaylandEnv Server

-- | The state of a server: its socket, its connections to clients, and what it serves.
data ServerEnv = ServerEnv
  { listenSocket :: Socket
  -- ^ The socket clients connect to.
  , socketPath :: FilePath
  , clients :: TVar (Map ClientID (ConnectionEnv Server))
  -- ^ Currently connected clients.
  , clientSerial :: TVar ClientID
  -- ^ Client counter, for identifying individual clients.
  , interfaceTable :: Map WlText InterfaceEntry
  -- ^ Table of interfaces supported by the server. This allows for adding in custom protocols.
  , eventHandlers :: IORef [EventHandler Server]
  -- ^ Server-side event handlers.
  , onRecoverable :: OnRecoverable
  -- ^ What to do with the `Recoverable` protocol violations of the server and its clients.
  , serverLogger :: Logger
  -- ^ Where the server and its clients log to.
  }

type role ConnectionEnv nominal

-- | The state of one connection, on either side: on a client its connection to the compositor,
-- on a server its connection to one client.
data ConnectionEnv (p :: Perspective) = ConnectionEnv
  { connectionSocket :: Socket
  -- ^ The socket of this connection.
  , sendQueue :: TQueue Encoded
  -- ^ Messages waiting for the connection's writer thread, the only thread that writes to the socket. See `sendOutbox`.
  , sending :: TVar Sending
  -- ^ Whether the writer thread takes messages.
  , counter :: MVar (Maybe (ObjectID p))
  -- ^ The next `ObjectID` this side allocates that it never used. `Nothing` once its range is used up.
  , freeIDs :: TVar [AnyObjectID]
  -- ^ IDs this side allocated whose objects are gone, reused before new ones, the last freed first, as in libwayland.
  , nextPeerID :: IORef Word32
  -- ^ The highest ID the peer may give a new object: one past the highest it has used.
  , objects :: TVar (Map AnyObjectID (Word64, SomeObject))
  -- ^ Mutable `Map` of `objectID`s to the objects they represent, with the generation of each (see t'ObjRef').
  , generations :: TVar Word64
  -- ^ The generation of the next object registered.
  , globals :: IORef (Map GlobalName (WlText, Word32))
  -- ^ `Map` of global interfaces and their versions advertised by a compositor.
  , interfaceTable :: Map WlText InterfaceEntry
  -- ^ Table of interfaces supported by the client. This allows for adding in custom protocols.
  , eventHandlers :: IORef [EventHandler p]
  -- ^ Custom event handlers that run on received events.
  , objectHandlers :: TVar (Map AnyObjectID (Word64, [ObjectHandler p]))
  -- ^ The handlers of each object, with its generation.
  , fds :: TVar [Fd]
  -- ^ File descriptors received but not yet taken by a message, oldest first.
  , zombies :: TVar (Map AnyObjectID Zombie)
  -- ^ On a client, the objects it created and destroyed, which the server may still send events to until its @delete_id@.
  , onRecoverable :: OnRecoverable
  -- ^ What to do with this connection's `Recoverable` protocol violations.
  , logger :: Logger
  -- ^ Where this connection logs to.
  }

-- | The interface of an object a client destroyed. The events the server sent it before it learned of that are decoded
-- as this interface's, so the fds they carry are taken and closed, not left for the next event.
data Zombie where
  Zombie :: (Interface i) => Proxy i -> Zombie

-- | Error saying: The connection is over. The peer reported a violation with @wl_display.error@,
-- or sent something invalid. This represents a wire value so it carries no t'TObjectID' or `ErrorCode`.
data ProtocolError = ProtocolError
  { object :: WlObjectID
  , code :: Word32
  , message :: WlString
  }
  deriving stock (Show)

instance Exception ProtocolError where
  displayException e =
    "wayland protocol error on object " <> show e.object <> " (code " <> show e.code <> "): " <> show e.message

-- | Enums a protocol declares as error codes (@\<enum name="error"\>@).
class ErrorCode e where
  errorCode :: e -> Word32

-- | Error saying: A message failed validation before it was sent. Nothing reached the peer and
-- the connection is still usable.
newtype InvalidMessage = InvalidMessage ProtocolError
  deriving stock (Show)

instance Exception InvalidMessage where
  displayException (InvalidMessage e) = "message not sent: " <> displayException e

-- | Error saying: A message was not sent, because it is to or names an object that was destroyed.
-- Nothing of the t'Outbox' it was in was sent.
newtype DestroyedObject = DestroyedObject AnyObjectID
  deriving stock (Show)
  deriving anyclass (Exception)

-- | Error saying: The compositor does not advertise a global the client requires.
newtype MissingGlobal = MissingGlobal WlText
  deriving stock (Show)

instance Exception MissingGlobal where
  displayException (MissingGlobal iface) = "the compositor does not advertise the required global " <> show iface

-- | The connection could not be made or was lost.
data ConnectionError
  = NoSocket String
  | Disconnected
  deriving stock (Show)
  deriving anyclass (Exception)

{-# WARNING in "x-stub" stub "Handled by a stub: this message is not fully implemented." #-}

-- | Placeholder for a message which is not fully implemented yet.
-- Avoid using this function if possible. Instead implement an interface fully or ditch it.
-- Partial interfaces are worse than an unimplemented one because they have inconsistent behaviour.
-- Use this instead of just `pass` or only forwarding as it warns at compile time and logs at runtime.
stub :: (Message m, Object o) => o -> m -> Wayland p ()
stub obj msg = logWarn $ "unimplemented " <> showMessage (toObjectID obj.ref) msg

-- | Placeholder for a message which are not implemented and not planned to be due to being deprecated.
stubDeprecated :: (Message m, Object o) => o -> m -> Wayland p ()
stubDeprecated obj msg = logInfo $ "unimplemented (deprecated): " <> showMessage (toObjectID obj.ref) msg

-- | Put a message in the outbox as the sender. Returns an empty t`Outbox` if called from a receiving side.
forwardMessage :: (Message m, Object o) => o -> m -> Wayland p Outbox
forwardMessage i m = do
  me <- getPerspective
  pure $ if sender m == me then outgoingMessage m i.ref else mempty

-- | Put a message into an t'Outbox' no matter the side. If you want per side behaviour look at `forwardMessage`.
outgoingMessage :: (Message m) => m -> ObjRef i -> Outbox
outgoingMessage m o = Outbox [Queued (coerce o) m]

-- | Which side this is.
getPerspective :: Wayland p Perspective
getPerspective =
  asks $ \case
    ClientEnv{} -> Client
    ClientServerEnv{} -> Server

-- | 'catch' for the Wayland monad.
catchW :: (Exception e) => Wayland p a -> (e -> Wayland p a) -> Wayland p a
catchW act handler = do
  env <- ask
  liftIO $ runReaderT act env `catch` \e -> runReaderT (handler e) env

-- | What `protocolViolation` does with a `Recoverable` violation. `Unrecoverable` ones are always rejected.
data OnRecoverable
  = -- | Reject it like an `Unrecoverable` one.
    Reject
  | -- | Log it as a warning, and carry on.
    Warn
  deriving stock (Show, Eq)

type role Severity nominal

-- | How bad a protocol violation is. Its type is what `protocolViolation` returns.
data Severity r where
  -- | This side cannot carry on: always rejected, and `protocolViolation` does not return.
  Unrecoverable :: Severity a
  -- | This side can carry on: handled as the environment's `OnRecoverable` says.
  --   If it is only logged, `protocolViolation` returns and the caller carries on with its fallback.
  Recoverable :: Severity ()

-- | Report that a message broke the protocol. The one place handlers report protocol errors.
--
-- A rejected violation throws a t'ProtocolError'. In the peer's message that ends the connection.
-- In this side's own message, 'Sayland.Object.sendMsg' turns it into an t'InvalidMessage' and nothing is sent.
--
-- > Event_wl_display_delete_id n -> case mkWlObjectID n of
-- >   Just oid -> forget oid
-- >   Nothing -> protocolViolation Recoverable msg display Err_invalid_object [wl|delete_id for the null object|]
-- >
-- > surface <- getInterface surfaceId >>= maybe (protocolViolation Unrecoverable msg obj Err_invalid_object [wl|no such surface|]) pure
protocolViolation :: (Message m, ToObjectID o, ErrorCode e) => Severity r -> m -> o -> e -> WlText -> Wayland p r
protocolViolation severity msg o code text = case severity of
  Unrecoverable -> protocolError o code text
  Recoverable -> do
    policy <- getConnectionEnv <&> (.onRecoverable)
    case policy of
      Reject -> protocolError o code text
      Warn -> do
        me <- getPerspective
        logWarn $ "ignored protocol violation in " <> whose (sender msg == me) <> " on object " <> show (toObjectID o) <> ": " <> show text
  where
    whose own = if own then "this side's own message, which is sent anyway," else "a message from the peer"

-- | End the connection with a protocol error on an object.
-- This is used when the error is known before even decoding the message, otherwise use `protocolViolation`
protocolError :: (ToObjectID o, ErrorCode e) => o -> e -> WlText -> Wayland p a
protocolError o code text = throwIO $ ProtocolError (Just $ toObjectID o) (errorCode code) (Just text)

-- | Helper. The value in a 'Maybe', or the fallback action if there's none.
whenNothing :: (Applicative f) => Maybe a -> f a -> f a
whenNothing m fallback = maybe fallback pure m

-- | Get the ConnectionEnv behind the Wayland monad.
getConnectionEnv :: Wayland p (ConnectionEnv p)
getConnectionEnv =
  asks $ \case
    ClientEnv env -> env
    ClientServerEnv _ env _ -> env

-- | The logger, and the client this connection serves if this is the server.
getLogger :: Wayland p (Logger, Maybe ClientID)
getLogger =
  asks $ \case
    ClientEnv env -> (env.logger, Nothing)
    ClientServerEnv _ env client -> (env.logger, Just client)

-- | Log a line at the given level. On the server, it is tagged with the client this connection serves.
logAt :: LogLevel -> String -> Wayland p ()
logAt level text = getLogger >>= \(logger, client) -> logWith logger level client text

-- | Log a line at the level in the name. See `logAt`.
logDebug, logInfo, logWarn, logError :: String -> Wayland p ()
logDebug = logAt LogDebug
logInfo = logAt LogInfo
logWarn = logAt LogWarn
logError = logAt LogError

-- | Log a message that went over the wire in the given direction, at `LogDebug`.
logMessage :: (Message m) => Direction -> AnyObjectID -> m -> Wayland p ()
logMessage direction oid msg = do
  (logger, client) <- getLogger
  when (LogDebug >= logger.minLevel) . liftIO . logger.writeMessage direction client $ showMessage oid msg

-- | Log to stderr from `LogWarn` up, or from `LogDebug` up (every message included) when @WAYLAND_DEBUG@ names
-- the given side: @1@ for both, @client@ or @server@ for one.
--
-- Reads the environment, so it is NOT safe to call while another thread sets environment variables.
-- Blame C: <https://www.evanjones.ca/setenv-is-not-thread-safe.html>
defaultLogger :: Perspective -> IO Logger
defaultLogger = \case
  Client -> defaultLoggerFor (.client)
  Server -> defaultLoggerFor (.server)

-- | Run something only on the server side. Used for implementing interfaces. Gives `mempty` on the client.
onServer :: (Monoid a) => Wayland Server a -> Wayland p a
onServer k =
  ask >>= \case
    ClientServerEnv{} -> k
    ClientEnv{} -> pure mempty

-- | Run something only on the client side. Used for implementing interfaces. Gives `mempty` on the server.
onClient :: (Monoid a) => Wayland Client a -> Wayland p a
onClient k =
  ask >>= \case
    ClientServerEnv{} -> pure mempty
    ClientEnv{} -> k

-- | Send a raw message over the wire, without running its handler.
sendMessage :: (Message m) => m -> ObjRef i -> Wayland p ()
sendMessage e o = sendOutbox $ outgoingMessage e o

-- | Queue the messages of an t'Outbox' for the connection's writer thread, which sends them in order, then remove the
-- objects they destroyed. All in one transaction, so no other thread's messages go in between them, and no other
-- thread can give a destroyed object's ID to a new one before the message destroying it is queued.
--
-- Throws t'SizeTooLarge', queuing none of them, if one is larger than `maxMessageSize`, which the peer would reject.
-- Throws t'DestroyedObject', queuing none of them, if one is to or names an object that is gone.
-- Throws `Disconnected` if the connection is closing, or a send failed because the peer hung up.
sendOutbox :: Outbox -> Wayland p ()
sendOutbox = void . sendOutboxIf (pure True)

-- | `sendOutbox`, only if @alive@ holds in the transaction that queues the messages. Gives whether it did.
sendOutboxIf :: STM Bool -> Outbox -> Wayland p Bool
sendOutboxIf alive (Outbox queued) = do
  let encoded = [(toObjectID o, getOpcode m, runWirePut (putMessage m), showMessage (toObjectID o) m) | Queued o m <- queued]
      sizes = [fromIntegral headerSize + BS.length body | (_, _, (body, _), _) <- encoded]
  for_ (filter (> maxMessageSize) sizes) $ throwIO . SizeTooLarge
  env <- getConnectionEnv
  me <- getPerspective
  let stale = map toObjectID <$> filterM (fmap not . isCurrent env) [ref | Queued o m <- queued, ref <- o : messageRefs m]
      removeAll = for_ [o | Dropped o <- queued] $ removeDropped me env
  queueEncoded alive stale removeAll =<< liftIO (traverse (\(o, opcode, wire, shown) -> queueable o opcode wire shown) encoded)

-- | Whether a reference still refers to the object registered with its ID.
isCurrent :: ConnectionEnv p -> ObjRef a -> STM Bool
isCurrent env ref = (== Just ref.generation) . fmap fst . Map.lookup (toObjectID ref) <$> readTVar env.objects

-- | Remove an object a message destroyed, now that the message is queued. A client keeps a t'Zombie' of an object it
-- created until the server's @delete_id@ for it, and then reuses its ID. A server reuses its own IDs right away.
removeDropped :: Perspective -> ConnectionEnv p -> ObjRef () -> STM ()
removeDropped me env ref = do
  let oid = toObjectID ref
  objects <- readTVar env.objects
  case Map.lookup oid objects of
    Just (generation, SomeObject (_ :: o)) | generation == ref.generation -> do
      writeTVar env.objects $ Map.delete oid objects
      modifyTVar' env.objectHandlers $ Map.delete oid
      case (me, allocatedBy oid) of
        -- The server sends @delete_id@ only for the objects the client created, so only those get a zombie, as in libwayland.
        (Client, Client) -> modifyTVar' env.zombies . Map.insert oid $ Zombie (Proxy @(IfaceOf o))
        (Server, Server) -> modifyTVar' env.freeIDs (oid :)
        _ -> pass
    _ -> pass

-- | Queue bytes for an object without checking they make a message, for tests that send malformed ones.
queueRawMessage :: AnyObjectID -> Word16 -> WirePut () -> Wayland p ()
queueRawMessage o opcode putArgs =
  void . queueEncoded (pure True) (pure []) pass . pure =<< liftIO (queueable o opcode (runWirePut putArgs) ("raw message, opcode " <> show opcode <> " to " <> show o))

-- | Encode a message for the send queue, duplicating its file descriptors.
queueable :: AnyObjectID -> Word16 -> (BS.ByteString, [Fd]) -> String -> IO Encoded
queueable target opcode (body, sent) shown = do
  fds <- traverse dupCloexec sent
  pure Encoded{target, opcode, body, fds, shown}

-- | Queue encoded messages and then run @after@, if @alive@ holds, and unless the writer thread no longer takes them or
-- @stale@ gives the objects they are to or name that are gone. Gives whether it queued them. The first messages start
-- the writer thread.
queueEncoded :: STM Bool -> STM [AnyObjectID] -> STM () -> [Encoded] -> Wayland p Bool
queueEncoded alive stale after messages = do
  env <- getConnectionEnv
  (logger, client) <- getLogger
  let queue = for_ messages (writeTQueue env.sendQueue) >> after
      refuse :: (Exception e) => e -> STM (IO Bool)
      refuse e = pure $ for_ messages discard >> throwIO e
  -- Masked, so the thread that queues the first messages starts the writer thread before anything can kill it.
  liftIO $ mask $ \restore ->
    join . atomically $
      alive >>= \case
        False -> pure $ False <$ for_ messages discard
        True ->
          stale >>= \case
            oid : _ -> refuse $ DestroyedObject oid
            [] | null messages -> pure True <$ after
            [] ->
              readTVar env.sending >>= \case
                Idle -> do
                  writeTVar env.sending Open
                  queue
                  pure $ True <$ (forkIO . restore $ writeLoop logger client env)
                Open -> pure True <$ queue
                _ -> refuse Disconnected

-- | Close the duplicated file descriptors of a message that was sent, or will not be.
discard :: Encoded -> IO ()
discard message = for_ message.fds closeFd

-- | The writer thread of a connection, the only thread that writes to its socket. It sends what is queued, in order,
-- logging each message as it goes out, so the log shows them in the order they go over the wire. It stops once the
-- connection is closing and nothing is left to send, or when a send fails.
writeLoop :: Logger -> Maybe ClientID -> ConnectionEnv p -> IO ()
writeLoop logger client env = do
  next <-
    atomically $
      (Just <$> readTQueue env.sendQueue) `orElse` do
        readTVar env.sending >>= \case
          Closing -> writeTVar env.sending Stopped $> Nothing
          _ -> retry
  case next of
    Nothing -> pass
    Just message -> do
      sent <- try . (`finally` discard message) $ do
        when (LogDebug >= logger.minLevel) . logger.writeMessage Sent client $ message.shown
        peerGone $ sendEncoded env.connectionSocket message.target message.opcode message.body message.fds
      case sent of
        Right () -> writeLoop logger client env
        Left (e :: SomeException) -> do
          -- What was queued after the message that failed will not be sent either.
          unsent <- atomically $ writeTVar env.sending Stopped >> flushTQueue env.sendQueue
          for_ unsent discard
          case fromException e of
            Just Disconnected -> pass
            _ -> logWith logger LogError client $ "sending failed: " <> displayException e

-- | Close a connection: stop taking messages, wait for the writer thread to send what is queued, then close the socket.
-- Threads sending afterwards get `Disconnected`. Closing a connection again does nothing.
closeConnection :: ConnectionEnv p -> IO ()
closeConnection env = do
  atomically . modifyTVar' env.sending $ \case
    Idle -> Stopped
    Open -> Closing
    other -> other

  atomically $
    readTVar env.sending >>= \case
      Stopped -> pass
      _ -> retry

  close env.connectionSocket

-- | Report the socket errors that mean the peer hung up (@EPIPE@, @ECONNRESET@) as `Disconnected`.
peerGone :: IO a -> IO a
peerGone act = catchJust (guard . isResourceVanishedError) act $ \_ -> throwIO Disconnected
