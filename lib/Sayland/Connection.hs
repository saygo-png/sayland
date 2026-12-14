{-# LANGUAGE RecordWildCards #-}

-- | Description : Everything that has to do with making and keeping connections.
module Sayland.Connection (module Sayland.Connection) where

import Control.Concurrent (forkFinally, killThread, myThreadId, threadDelay, throwTo)
import Control.Exception (AsyncException (ThreadKilled), IOException, bracket, bracketOnError, catch, displayException, finally, fromException, onException)
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Reader
import Data.Binary (Word16)
import Data.ByteString qualified as BS
import Data.Data (Proxy, cast)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Traversable (for)
import Network.Socket
import Sayland.Internal.Core
import Sayland.Internal.Prelude
import Sayland.Internal.Protocols.Wayland
import Sayland.Internal.Protocols.Wayland.Generated
import Sayland.Log
import Sayland.Object (sendMsg)
import Sayland.Wire
import System.Posix (closeFd, removeLink)

-- Listeners {{{

-- | Listen for client connections and handle them with `handleIncomingClient`.
listenForClients :: (MonadIO m) => ServerEnv -> m ()
listenForClients env = do
  (sock, _) <- liftIO $ accept env.listenSocket
  handleIncomingClient env sock
  listenForClients env

-- | Deal with an incoming client, creating its connection environment and updating the server state.
handleIncomingClient :: (MonadIO m) => ServerEnv -> Socket -> m ()
handleIncomingClient env socket' = do
  clientenv <- liftIO $ newConnectionEnv socket' env.interfaceTable env.eventHandlers env.onRecoverable env.serverLogger
  serial' <- atomically $ do
    modifyTVar' env.clientSerial (+ 1)
    readTVar env.clientSerial
  atomically . modifyTVar' env.clients $ Map.insert serial' clientenv
  let logClient level = logWith env.serverLogger level (Just serial')
  liftIO $ logClient LogDebug "connected"
  void
    . liftIO
    . forkFinally (runReaderT (serveClient $ clientLoop socket') (ClientServerEnv env clientenv serial'))
    $ \ended -> do
      atomically . modifyTVar' env.clients $ Map.delete serial'
      closeConnection clientenv
      case ended of
        Left e | Just Disconnected <- fromException e -> logClient LogDebug "disconnected"
        Left e -> logClient LogError $ "disconnected: " <> displayException e
        Right () -> logClient LogDebug "disconnected"

-- | Run one client's connection. A protocol violation is reported to the client
-- before the connection is closed.
serveClient :: Wayland Server () -> Wayland Server ()
serveClient loop =
  loop `catchW` \(e :: ProtocolError) -> do
    sendMsg (WlDisplay wlDisplayId) (Event_wl_display_error (fromMaybe (toObjectID wlDisplayId) e.object) e.code (fromMaybe mempty e.message))
    throwIO e

-- | Handle communication between a server and a client in provided socket, works both on the server and the client.
-- File descriptors received for messages that never came are closed when it ends.
clientLoop :: (KnownPerspective p) => Socket -> Wayland p ()
clientLoop sock = do
  wayland <- ask
  env <- getConnectionEnv
  liftIO $ runReaderT (go "") wayland `finally` (atomically (swapTVar env.fds []) >>= mapM_ closeFd)
  where
    -- Handles every whole message it has before reading more, which could block while the peer waits for an answer.
    go :: (KnownPerspective p) => BS.ByteString -> Wayland p ()
    go bytes = case decodeMessage bytes of
      Right (oid, opcode, x, rest) -> handleMessage oid opcode x >> go rest
      Left Incomplete -> do
        env <- getConnectionEnv
        (more, newFds) <- liftIO . peerGone $ recvChunk sock
        -- Nothing to read from a stream socket means the peer closed it.
        when (BS.null more) $ throwIO Disconnected
        -- Forced, so appends don't pile up into nested thunks while the peer sends fds ahead of their messages.
        atomically . modifyTVar' env.fds $ \queued -> let all' = queued <> newFds in length all' `seq` all'
        go (bytes <> more)
      Left malformed -> throwIO malformed

-- | Deal with an inbound message. Checks if the `ObjectID` reference is valid.
-- if it is valid, the work is handed to `dispatchWith`.
handleMessage :: (KnownPerspective p) => WlObjectID -> Word16 -> BS.ByteString -> Wayland p ()
handleMessage oid' opcode msg = do
  env <- getConnectionEnv
  found <- atomically . for oid' $ \oid -> do
    live <- Map.lookup oid <$> readTVar env.objects
    dead <- Map.lookup oid <$> readTVar env.zombies
    pure (oid, live, dead)
  case found of
    Just (_, Just (_, SomeObject o), _) -> withIncoming o $ dispatchWith (applyIncoming o) o.ref opcode msg
    Just (oid, Nothing, Just (Zombie (_ :: Proxy i))) -> do
      -- An object the client destroyed, decoded only to close the fds it carries.
      (_ :: Event i, taken) <- takeMessage oid opcode msg
      liftIO $ mapM_ closeFd taken
      logDebug $ "ignored a message to destroyed object " <> show oid
    _ ->
      getPerspective >>= \case
        -- As libwayland does. A client sends nothing to an object once it has destroyed it.
        Server -> protocolError wlDisplayId Err_invalid_object . wlTextLossy $ "invalid object " <> T.show oid'
        -- Its fds can't be told apart from the next message's, as its interface is unknown.
        Client -> logWarn $ "ignored a message to unknown object " <> show oid'

-- | Decode a message, taking the fds it carries off `fds`. Gives the message and the fds it took.
takeMessage :: (Message m) => AnyObjectID -> Word16 -> BS.ByteString -> Wayland p (m, [Fd])
takeMessage oid opcode msg = do
  env <- getConnectionEnv
  me <- getPerspective
  -- Decoding is pure, so the message takes its fds and the references of its object args in one transaction.
  decoded <- atomically $ do
    fds <- readTVar env.fds
    objects <- readTVar env.objects
    case runGetMessage (resolverOf me objects) opcode fds msg of
      Left err -> pure $ Left err
      Right (message, leftover) -> do
        writeTVar env.fds $! leftover
        let taken = take (length fds - length leftover) fds
        pure $ Right (message, taken)
  case decoded of
    Left (UnknownObject arg) -> protocolError wlDisplayId Err_invalid_object . wlTextLossy $ "invalid object " <> T.show (fromAnyObjectID arg)
    -- Malformed for the protocol: reported like a violation the handler found, which a server sends to the client.
    Left err -> protocolError oid Err_invalid_method . wlTextLossy $ "malformed message with opcode " <> T.show opcode <> ": " <> T.show err
    Right taken -> pure taken

-- | Parse a message for an object and run the given handler on it, send what the handler gives to send, then run any
-- registered t'EventHandler's.
--
-- Another thread can destroy the object while the handler runs. Its messages are queued only if the object is still
-- there when they are, so they don't go out after the destroy: then the message counts as one that reached the object
-- once it was destroyed, and is ignored, so the t'HandleAfter' handlers don't run.
dispatchWith :: (Message m) => (m -> Wayland p Outbox) -> ObjRef i -> Word16 -> BS.ByteString -> Wayland p ()
dispatchWith handle ref opcode msg = do
  env <- getConnectionEnv
  let oid = toObjectID ref
  (message, _) <- takeMessage oid opcode msg
  logMessage Received oid message
  handlers <- readIORef env.eventHandlers
  forM_ handlers $ \case
    (HandleBefore f) -> forM_ (cast message) $ f oid
    _ -> pass
  sent <- sendOutboxIf (isCurrent env ref) =<< handle message
  if sent
    then do
      forM_ handlers $ \case
        (HandleAfter f) -> forM_ (cast message) $ f oid
        _ -> pass
      own <- Map.lookup oid <$> readTVarIO env.objectHandlers
      forM_ own $ \(generation, objectHandlers) ->
        when (generation == ref.generation) . forM_ objectHandlers $ \(ObjectHandler f) -> forM_ (cast message) f
    else logDebug $ "ignored a message to " <> show oid <> ", destroyed while it was handled"

-- }}}

-- Clients {{{

-- | Connect to the compositor (see `waylandSetup`) and run a client on that connection, with its event loop running
-- in the background (see `withEventLoop`). The connection is closed once the client returns or throws.
--
-- > main = withWaylandClient (waylandTable <> xdg_shellTable) $ do
-- >   registry <- getWlDisplay >>= \display -> newObject display #get_registry
-- >   roundtrip
-- >   compositor <- bindToInterface Wl_compositor registry
-- >   ...
-- >   untilDisconnected
withWaylandClient :: ProtocolTable -> Wayland Client a -> IO a
withWaylandClient protocolTable client = bracket (waylandSetup protocolTable) waylandClose $ runReaderT (withEventLoop client)

-- | Run a client with the connection's event loop running in another thread, which receives the compositor's
-- events and runs their handlers. The client runs in the calling thread, which matters for bound threads.
--
-- If the event loop ends, the exception it ended with is thrown to the client: t'ConnectionError' `Disconnected`
-- when the compositor hangs up, or a t'ProtocolError' it reported. The event loop is stopped once the client returns or throws.
withEventLoop :: Wayland Client a -> Wayland Client a
withEventLoop client = do
  env <- ask
  conn <- getConnectionEnv
  liftIO $ do
    caller <- myThreadId
    -- The loop only ends with an exception. Hand it to the client, unless the client returning stopped the loop.
    let handOver = \case
          Left e | fromException e /= Just ThreadKilled -> throwTo caller e
          _ -> pass
    loopThread <- forkFinally (runReaderT (clientLoop conn.connectionSocket) env) handOver
    runReaderT client env `finally` killThread loopThread

-- | Block until the compositor hangs up, then return. Other ways the event loop can end are rethrown.
-- Use at the end of a client started with `withWaylandClient` or `withEventLoop` that runs until the compositor goes away.
-- A hangup before this is called is thrown at the client like any other error of the event loop.
untilDisconnected :: Wayland Client ()
untilDisconnected =
  liftIO (forever $ threadDelay 1_000_000_000) `catchW` \case
    Disconnected -> pass
    e -> throwIO e

-- | Close a client's connection to the compositor.
-- This is smart in that it stops messages from being enqueued, and waits till the existing ones are sent
-- before fully closing.
waylandClose :: WaylandEnv Client -> IO ()
waylandClose (ClientEnv conn) = closeConnection conn

-- }}}

-- | Connect to the compositor in @WAYLAND_DISPLAY@, or the first socket found in @XDG_RUNTIME_DIR@.
waylandSetup :: ProtocolTable -> IO (WaylandEnv Client)
waylandSetup protocolTable =
  getSocketPath openSocketName >>= \case
    Just path -> do
      env <- waylandConnect protocolTable path
      runReaderT (logDebug $ "connected to " <> show path) env
      pure env
    Nothing -> throwIO $ NoSocket "couldn't find `$WAYLAND_DISPLAY`, nor any open socket."

-- | Create a server listening on a free socket name in @XDG_RUNTIME_DIR@, like @wayland-0@.
-- Accept its clients with `listenForClients`, and close it with `waylandServerClose`.
waylandServerSetup :: ProtocolTable -> IO ServerEnv
waylandServerSetup protocolTable =
  getSocketPath availableSocketName >>= \case
    Just path -> do
      env <- waylandListen protocolTable path
      logWith env.serverLogger LogDebug Nothing $ "listening on " <> show path
      pure env
    Nothing -> throwIO $ NoSocket "couldn't find `$XDG_RUNTIME_DIR`, nor a free socket name in it."

-- | Create a server listening on a new socket at the given path.
waylandListen :: ProtocolTable -> FilePath -> IO ServerEnv
waylandListen protocolTable socketPath = do
  listenSocket <- bracketOnError (socket AF_UNIX Stream defaultProtocol) close $ \sock -> do
    bind sock $ SockAddrUnix socketPath
    -- The file is the server's once bound, so it goes too if listening fails.
    listen sock 128 `onException` removeLink socketPath
    pure sock
  clients <- newTVarIO mempty
  clientSerial <- newTVarIO 0
  eventHandlers <- newIORef mempty
  serverLogger <- defaultLogger Server
  pure ServerEnv{interfaceTable = Map.fromList protocolTable, onRecoverable = Reject, ..}

-- | Close a server's connections to its clients and its socket, and remove the socket's file.
-- What was queued for the clients is dropped: shutting the sockets down first stops a writer thread waiting on a
-- client that does not read.
waylandServerClose :: ServerEnv -> IO ()
waylandServerClose env = do
  clients <- readTVarIO env.clients
  forM_ clients $ \conn -> shutdown conn.connectionSocket ShutdownBoth `catch` \(_ :: IOException) -> pass
  forM_ clients closeConnection
  close env.listenSocket
  removeLink env.socketPath

-- | Connect to the compositor socket at the given path.
waylandConnect :: ProtocolTable -> FilePath -> IO (WaylandEnv Client)
waylandConnect protocolTable path = do
  sock <- bracketOnError (socket AF_UNIX Stream defaultProtocol) close $ \sock -> sock <$ connect sock (SockAddrUnix path)
  eventHandlers <- newIORef mempty
  ClientEnv <$> (newConnectionEnv sock (Map.fromList protocolTable) eventHandlers Reject =<< defaultLogger Client)

-- | Create the initial state of a new connection. Its writer thread (see `writeLoop`) starts once it first sends, and
-- stops once the connection is closed with `closeConnection`.
newConnectionEnv ::
  forall p. (KnownPerspective p) => Socket -> Map.Map WlText InterfaceEntry -> IORef [EventHandler p] -> OnRecoverable -> Logger -> IO (ConnectionEnv p)
newConnectionEnv connectionSocket interfaceTable eventHandlers onRecoverable logger = do
  sendQueue <- atomically newTQueue
  sending <- newTVarIO Idle
  counter <- newMVar (Just firstObjectID)
  nextPeerID <- newIORef $ case toAnyObjectID (firstObjectID @p) of
    FromClient _ -> 0xff000000 -- This is a client, the first ID a server allocates.
    FromServer _ -> 2 -- This is a server, the first ID a client allocates after wl_display.
  freeIDs <- newTVarIO []
  objects <- newTVarIO $ Map.singleton (toObjectID wlDisplayId) (wlDisplayId.generation, SomeObject $ WlDisplay wlDisplayId)
  generations <- newTVarIO $ wlDisplayId.generation + 1
  globals <- newIORef mempty
  fds <- newTVarIO []
  zombies <- newTVarIO mempty
  objectHandlers <- newTVarIO mempty
  pure ConnectionEnv{..}

-- vim: foldmethod=marker
