{-# LANGUAGE DeriveAnyClass #-}
{-# OPTIONS_HADDOCK not-home #-}

-- | Description : Internals of Sayland.Object.
module Sayland.Internal.Object (module Sayland.Internal.Object) where

import Control.Exception (Exception, onException)
import Control.Monad
import Control.Monad.Reader (ask, liftIO, runReaderT)
import Data.Data
import Data.Map qualified as Map
import Data.Maybe (listToMaybe)
import Data.Word (Word64)
import Sayland.Internal.Core
import Sayland.Internal.Prelude
import Sayland.Wire

-- | Run a handler on the events of one object that a label names, with their arguments, after the object handled them:
-- @addObjectHandler layerSurface #configure $ \\serial width height -> ...@. The handler goes away with the object.
-- For a handler on the messages of every object, see `addAnyObjectHandler`.
addObjectHandler :: (Object o) => o -> EventLabel (IfaceOf o) f -> f -> Wayland Client ()
addObjectHandler obj (EventLabel match) handler = do
  env <- getConnectionEnv
  let add =
        Just . \case
          Just (generation, handlers) | generation == obj.ref.generation -> (generation, handlers <> [new])
          _ -> (obj.ref.generation, [new])
      new = ObjectHandler $ \event -> sequence_ (match handler event)
  atomically . modifyTVar' env.objectHandlers $ Map.alter add (toObjectID obj.ref)

-- | Run a handler on the messages of its type that any object gets, after the object handled them:
-- @addAnyObjectHandler $ \\case Event_wl_registry_global name interface version -> ...; _ -> pass@.
-- The handler stays for the whole connection. On a compositor, it runs on the messages of every client.
-- For a handler on one object, see `addObjectHandler`.
addAnyObjectHandler :: (Message m) => (m -> Wayland p ()) -> Wayland p ()
addAnyObjectHandler handler = addAnyObjectHandlerWithID (const handler)

-- | `addAnyObjectHandler`, with the ID of the object that got the message.
addAnyObjectHandlerWithID :: (Message m) => (AnyObjectID -> m -> Wayland p ()) -> Wayland p ()
addAnyObjectHandlerWithID handler = do
  env <- getConnectionEnv
  atomicModifyIORef' env.eventHandlers $ \handlers -> (HandleAfter handler : handlers, ())

-- | Takes the next `ObjectID` from the counter. Prefer `newObject`, or `withNewObjectID` to send the message yourself.
-- The peer must get new IDs in the order they were allocated. An ID made with this alone does not ensure that.
newObjectID :: (IDRange p, KnownPerspective p) => Wayland p (ObjectID p)
newObjectID = withNewObjectID pure

-- | Error saying: Sayland ran out of numbers for `objectID`'s. Every ID of this side's range is in use,
-- or is waiting for the peer to free it.
data ObjectIDsExhausted = ObjectIDsExhausted
  deriving stock (Show)
  deriving anyclass (Exception)

-- | Allocate an `ObjectID` and send the message creating the object with it, Done as one step using a lock.
-- libwayland ends the connection of a peer whose new IDs arrive out of order, so allocating and queuing the message must
-- not interleave. The writer thread sends messages in the order they were queued.
withNewObjectID :: (IDRange p, KnownPerspective p) => (ObjectID p -> Wayland p a) -> Wayland p a
withNewObjectID send = do
  env <- getConnectionEnv
  waylandEnv <- ask
  liftIO . modifyMVar env.counter $ \next -> do
    reused <- atomically . stateTVar env.freeIDs $ \ids -> (objectID . fromAnyObjectID =<< listToMaybe ids, drop 1 ids)
    (oid, next') <- case reused of
      Just oid -> pure (oid, next)
      Nothing -> maybe (throwIO ObjectIDsExhausted) (\oid -> pure (oid, succObjectID oid)) next
    -- The ID is given back if the message isn't sent, so no object the handler registered may keep it.
    let forget = atomically $ do
          modifyTVar' env.objects . Map.delete $ toAnyObjectID oid
          modifyTVar' env.objectHandlers . Map.delete $ toAnyObjectID oid
          forM_ reused $ \i -> modifyTVar' env.freeIDs (toAnyObjectID i :)
    result <- runReaderT (send oid) waylandEnv `onException` forget
    pure (next', result)

-- | Create an object and tell the peer about it, like @newObject subcompositor $ #get_subsurface child.ref parent.ref@.
-- Used by users to create objects. Should not be used in handler implementations.
--
-- The object is looked up after its handler registered it and before the message goes out.
-- The peer can only answer (and destroy the object, like a @wl_callback@) once the message reached it, so the object must still be there.
newObject ::
  (Object parent, Object child, KnownPerspective p, IDRange p) =>
  parent -> (TObjectID (IfaceOf child) -> Outgoing p (IfaceOf parent)) -> Wayland p child
newObject parent mkMsg = withNewObjectID $ \i -> do
  let oid = TObjectID (toAnyObjectID i)
  outbox <- emitMsg parent (mkMsg oid)
  child <-
    getInterface oid
      >>= maybe (error $ "sayland bug: handler did not register object " <> show (toObjectID oid)) pure
  child <$ sendOutbox outbox

-- | Apply a handler associated with a message and then send it. If the message is malformed
-- i.e the handler throws t`ProtocolError`, this will throw t`InvalidMessage` and the message will NOT be sent.
-- A message larger than `maxMessageSize` is not sent either: this throws t`SizeTooLarge`, after the handler has run.
-- A message to or naming a destroyed object is not sent either: this throws t`DestroyedObject`, even if its ID was reused.
-- If necessary raw messages without state changes can be sent using the internal `sendMessage`
--
-- With @OverloadedLabels@, a request can be written as a label: @sendMsg surface #commit@ is
-- @sendMsg surface Request_wl_surface_commit@.
sendMsg :: (KnownPerspective p, Object o) => o -> Outgoing p (IfaceOf o) -> Wayland p ()
sendMsg i m = emitMsg i m >>= sendOutbox

-- | Apply the handler of a message this side sends and return the resulting t`Outbox`
-- This function throws t`InvalidMessage`s if a handler throws t`ProtocolError`.
emitMsg :: (KnownPerspective p, Object o) => o -> Outgoing p (IfaceOf o) -> Wayland p Outbox
emitMsg i m = applyOutgoing i m `catchW` \(e :: ProtocolError) -> throwIO $ InvalidMessage e

-- Alias of `applyIncoming` for name consistency.
receiveMsg :: (Object o, KnownPerspective p) => o -> Incoming p (IfaceOf o) -> Wayland p Outbox
receiveMsg = applyIncoming

-- | Get the object with an ID. An ID kept from earlier may name a newer object by now: keep an t'ObjRef' instead.
getInterface :: (Object o) => TObjectID (IfaceOf o) -> Wayland p (Maybe o)
getInterface oid = getConnectionEnv >>= atomically . flip getInterfaceSTM oid

-- | `getInterface` inside a transaction, given the connection the object belongs to.
getInterfaceSTM :: (Object o) => ConnectionEnv p -> TObjectID (IfaceOf o) -> STM (Maybe o)
getInterfaceSTM env oid = fmap snd <$> lookupObject env oid

-- | The object a reference refers to. `Nothing` once it is destroyed, even if a new object has its ID.
readObjRef :: (Object o) => ObjRef (IfaceOf o) -> Wayland p (Maybe o)
readObjRef ref = getConnectionEnv >>= atomically . flip readObjRefSTM ref

-- | `readObjRef` inside a transaction, given the connection the object belongs to.
readObjRefSTM :: (Object o) => ConnectionEnv p -> ObjRef (IfaceOf o) -> STM (Maybe o)
readObjRefSTM env ref = current <$> lookupObject env ref.refID
  where
    current = \case
      Just (generation, o) | generation == ref.generation -> Just o
      _ -> Nothing

-- | The object with an ID, if it has the interface the ID says, and its generation.
lookupObject :: (Object o) => ConnectionEnv p -> TObjectID (IfaceOf o) -> STM (Maybe (Word64, o))
lookupObject env (TObjectID oid) = (traverse proxyInterface <=< Map.lookup oid) <$> readTVar env.objects

-- | Cast provided interface into proxied type.
proxyInterface :: forall i. (Typeable i) => SomeObject -> Maybe i
proxyInterface (SomeObject o) = cast o
