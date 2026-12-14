{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_HADDOCK not-home #-}

-- | Description: Internals of Sayland.Protocols.Wayland
module Sayland.Internal.Protocols.Wayland (module Sayland.Internal.Protocols.Wayland) where

import Control.Applicative ((<|>))
import Control.Exception (try)
import Control.Monad
import Control.Monad.IO.Class
import Data.Bifunctor (bimap)
import Data.Bool
import Data.Coerce (coerce)
import Data.Dynamic (Dynamic, fromDynamic, toDyn)
import Data.Foldable
import Data.Function
import Data.Functor
import Data.Int
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Text qualified as T
import Data.Traversable (for)
import Data.Typeable
import Data.Unique (Unique, newUnique)
import Foreign (ForeignPtr, nullPtr)
import Foreign.Concurrent qualified as Concurrent
import GHC.IORef (atomicSwapIORef)
import GHC.TypeError
import MMAP (MmapException (..), mapShared, mkMmapFlags, mmap, munmap, protRead, protWrite)
import Sayland.Internal.Core
import Sayland.Internal.Object
import Sayland.Internal.Prelude
import Sayland.Internal.Protocols.Wayland.Generated
import Sayland.Wire
import System.Posix (closeFd, setFdSize)

-- | Reference to the t'Wl_display', whose ID is always 1 in Wayland. It is the first object registered, so it has the
-- generation after `deadGeneration`.
wlDisplayId :: ObjRef Wl_display
wlDisplayId = ObjRef (TObjectID . FromClient $ mkObjectID @Client @1) (deadGeneration + 1)

-- | Get the t'Wl_display' object which always exists during a connection.
getWlDisplay :: Wayland p WlDisplay
getWlDisplay = pure $ WlDisplay wlDisplayId

-- | Pattern aliases for convenience. These are deemed "global" errors so they are used often.
pattern Err_invalid_method, Err_implementation, Err_invalid_object, Err_no_memory :: Enum_wl_display_error
pattern Err_invalid_method = Enum_wl_display_error_invalid_method
pattern Err_implementation = Enum_wl_display_error_implementation
pattern Err_invalid_object = Enum_wl_display_error_invalid_object
pattern Err_no_memory = Enum_wl_display_error_no_memory

-- | A rectangle, described in pixels.
data Rectangle = Rectangle
  { position :: (Int32, Int32)
  , size :: (Int32, Int32)
  }
  deriving stock (Eq, Ord)

-- | Nothing or empty list means no change. In order to "reset" values, set them to the defaults - `Just Nothing` for the null object, normal transform, etc.
-- The offset is relative to the previous buffer, so `Nothing` is the same as @(0, 0)@.
--
-- Other protocols add to a content update through `cuConstraints` and `cuOnApply`.
data ContentUpdate = ContentUpdate
  { cuSurface :: Maybe (ObjRef Wl_surface)
  , cuBuffer :: Maybe (Maybe WlBuffer)
  , cuOffset :: Maybe (Int32, Int32)
  , cuDamage :: [Rectangle]
  , cuDamageBuffer :: [Rectangle]
  , cuFrameCallbacks :: [ObjRef Wl_callback]
  , cuOpaqueRegion :: Maybe (Maybe (ObjRef Wl_region))
  , cuInputRegion :: Maybe (Maybe (ObjRef Wl_region))
  , cuBufferScale :: Maybe Int32
  , cuBufferTransform :: Maybe Enum_wl_output_transform
  , cuBufferRelease :: Maybe (ObjRef Wl_callback)
  , cuSubsurfaces :: Maybe SubsurfaceStack
  , cuConstraints :: [Constraint]
  -- ^ Conditions which must be @True@ before the compositor applies the update.
  , cuOnApply :: [STM ()]
  -- ^ Extra STM actions to perform when applying the update.
  , cuSyncUpdates :: Map (ObjRef Wl_surface) SyncContentUpdate
  -- ^ Content updates of child surfaces this update depends on.
  }

-- | Content update committed while its surface was not effectively synchronized as defined by @wl_surface.commit@.
-- It waits in its surface's queue until it can be applied.
newtype DesyncContentUpdate = DesyncContentUpdate ContentUpdate
  deriving newtype (Semigroup)

-- | Content update committed while its surface was effectively synchronized as defined by @wl_surface.commit@.
-- In other words, a child content update.
-- It is applied together with the next update of its parent.
newtype SyncContentUpdate = SyncContentUpdate ContentUpdate
  deriving newtype (Semigroup)

-- | Constraint that a content update must meet for the compositor to apply it.
-- Since constraint behaviour can differ for desync and sync updates, it must deal with both.
data Constraint = Constraint
  { whenDesync :: DesyncContentUpdate -> STM Bool
  -- ^ Checked for a t'DesyncContentUpdate'.
  , whenSync :: SyncContentUpdate -> STM Bool
  -- ^ Checked for a t'SyncContentUpdate'.
  }

instance Semigroup ContentUpdate where
  (<>) old new =
    ContentUpdate
      { cuSurface = new.cuSurface <|> old.cuSurface
      , cuBuffer = new.cuBuffer <|> old.cuBuffer
      , cuOffset = case (old.cuOffset, new.cuOffset) of
          (Just (x, y), Just (x', y')) -> Just (x + x', y + y')
          (a, b) -> b <|> a
      , cuDamage = new.cuDamage <> old.cuDamage
      , cuDamageBuffer = new.cuDamageBuffer <> old.cuDamageBuffer
      , cuFrameCallbacks = new.cuFrameCallbacks <> old.cuFrameCallbacks
      , cuOpaqueRegion = new.cuOpaqueRegion <|> old.cuOpaqueRegion
      , cuInputRegion = new.cuInputRegion <|> old.cuInputRegion
      , cuBufferScale = new.cuBufferScale <|> old.cuBufferScale
      , cuBufferTransform = new.cuBufferTransform <|> old.cuBufferTransform
      , cuBufferRelease = new.cuBufferRelease <|> old.cuBufferRelease
      , cuSubsurfaces = new.cuSubsurfaces <|> old.cuSubsurfaces
      , cuConstraints = old.cuConstraints <> new.cuConstraints
      , cuOnApply = old.cuOnApply <> new.cuOnApply
      , cuSyncUpdates = Map.unionWith (<>) old.cuSyncUpdates new.cuSyncUpdates
      }

instance Monoid ContentUpdate where
  mempty =
    ContentUpdate
      { cuSurface = Nothing
      , cuBuffer = Nothing
      , cuOffset = Nothing
      , cuDamage = []
      , cuDamageBuffer = []
      , cuFrameCallbacks = []
      , cuOpaqueRegion = Nothing
      , cuInputRegion = Nothing
      , cuBufferScale = Nothing
      , cuBufferTransform = Nothing
      , cuBufferRelease = Nothing
      , cuSubsurfaces = Nothing
      , cuConstraints = []
      , cuOnApply = []
      , cuSyncUpdates = mempty
      }

-- | A content update that has been committed, as a sync or a desync content update.
class CommittedUpdate u where
  -- | The update's content.
  contents :: u -> ContentUpdate

  -- | Check a constraint for this kind of update.
  checkConstraint :: Constraint -> u -> STM Bool

instance CommittedUpdate DesyncContentUpdate where
  contents (DesyncContentUpdate cu) = cu
  checkConstraint c = c.whenDesync

instance CommittedUpdate SyncContentUpdate where
  contents (SyncContentUpdate cu) = cu
  checkConstraint c = c.whenSync

-- | The role of a t'Wl_surface', as the value that gave it the role, like its @xdg_toplevel@.
-- @SurfaceRole ()@ means the surface has no role.
data SurfaceRole where SurfaceRole :: (Typeable a) => a -> SurfaceRole

-- Objects {{{

-- | The object implementing t'Wl_display'.
newtype WlDisplay = WlDisplay {ref :: ObjRef Wl_display}

-- | The object implementing t'Wl_registry'.
newtype WlRegistry = WlRegistry {ref :: ObjRef Wl_registry}

-- | The object implementing t'Wl_callback'.
data WlCallback = WlCallback {ref :: ObjRef Wl_callback, done :: TVar Bool}

-- | The object implementing t'Wl_compositor'.
newtype WlCompositor = WlCompositor {ref :: ObjRef Wl_compositor}

-- | A mapping of a shm pool's file. It is unmapped once nothing holds it.
data ShmMapping = ShmMapping {ptr :: ForeignPtr (), size :: Int32}

-- | The object implementing t'Wl_shm_pool'.
data WlShmPool = WlShmPool
  { ref :: ObjRef Wl_shm_pool
  , fd :: Fd
  -- ^ On the compositor, closed once `mapping` is garbage collected.
  , mapping :: IORef ShmMapping
  }

-- | The object implementing t'Wl_shm'.
data WlShm = WlShm {ref :: ObjRef Wl_shm, formats :: IORef [Enum_wl_shm_format]}

-- | What holds the contents of a t'Wl_buffer', like shared memory or a dmabuf.
data Buffer where Buffer :: (Typeable a) => a -> Buffer

-- | A buffer in a t'Wl_shm_pool': where it starts in the pool's mapping, its stride and its pixel format.
data ShmBuffer = ShmBuffer {offset :: Int32, stride :: Int32, mapping :: ShmMapping, format :: Enum_wl_shm_format}

-- | The object implementing t'Wl_buffer'.
data WlBuffer = WlBuffer
  { ref :: ObjRef Wl_buffer
  , buffer :: Buffer
  , width :: Int32
  , height :: Int32
  , identity :: Unique
  }

-- | Buffers are equal when they are the same object. Comparing IDs is not enough, as a destroyed buffer's ID can be reused.
instance Eq WlBuffer where
  a == b = a.identity == b.identity

-- | The surface role of a drag-and-drop icon, with the drag it belongs to.
newtype DndIcon = DndIcon Dnd

-- | A MIME type that data is offered in.
type Mimetype = WlText

-- | The object implementing t'Wl_data_offer'.
data WlDataOffer = WlDataOffer
  { ref :: ObjRef Wl_data_offer
  , acceptedMimetypes :: IORef [WlString]
  , offeredMimetypes :: IORef [Mimetype]
  , offer_data_device :: ObjRef Wl_data_device
  , offerSourceActions :: IORef Enum_wl_data_device_manager_dnd_action
  , offerActions :: IORef Enum_wl_data_device_manager_dnd_action
  , offerPreferredAction :: IORef Enum_wl_data_device_manager_dnd_action
  , selectedAction :: IORef Enum_wl_data_device_manager_dnd_action
  }

-- | The object implementing t'Wl_data_source'.
data WlDataSource = WlDataSource
  { ref :: ObjRef Wl_data_source
  , sourceOfferedMimetypes :: IORef [Mimetype]
  , sourceActions :: IORef Enum_wl_data_device_manager_dnd_action
  , sourceSelectedAction :: IORef Enum_wl_data_device_manager_dnd_action
  , sourceTargetMimetype :: IORef (Maybe Mimetype)
  , ownedByCompositor :: TVar Bool
  -- ^ Whether the client handed the source to the compositor.
  }

-- | Builder for an empty t'Enum_wl_data_device_manager_dnd_action'.
noDndAction :: Enum_wl_data_device_manager_dnd_action
noDndAction =
  Enum_wl_data_device_manager_dnd_action
    { dnd_action_none = True
    , dnd_action_ask = False
    , dnd_action_copy = False
    , dnd_action_move = False
    }

-- | A drag-and-drop session, started with @wl_data_device.start_drag@.
data Dnd = Dnd
  { source :: Maybe (ObjRef Wl_data_source)
  -- ^ If source is Nothing, Dnd is performed only within the same client.
  , origin :: ObjRef Wl_surface
  , icon :: Maybe (ObjRef Wl_surface)
  , grabSerial :: Word32
  }

-- | A drag-and-drop session as the client it enters sees it, from @wl_data_device.enter@ until leave or drop.
data DndClient = DndClient
  { target :: ObjRef Wl_surface
  , dndPosition :: (WlFixed, WlFixed)
  , offer :: Maybe (ObjRef Wl_data_offer)
  , enterSerial :: Word32
  }

-- | The selection set with @wl_data_device.set_selection@.
data Selection = Selection
  { source :: Maybe (ObjRef Wl_data_source)
  , eventSerial :: Word32
  }

-- | The selection as a client sees it, from @wl_data_device.selection@.
newtype SelectionClient = SelectionClient
  { offer :: Maybe (ObjRef Wl_data_offer)
  }

-- | The object implementing t'Wl_data_device'.
data WlDataDevice = WlDataDevice
  { ref :: ObjRef Wl_data_device
  , sources :: IORef [ObjRef Wl_data_source]
  , offers :: IORef [ObjRef Wl_data_offer]
  , dnd :: TVar (Maybe Dnd)
  -- ^ a Drag and Drop session
  , dndClient :: TVar (Maybe DndClient)
  -- ^ a Drag and Drop client session
  , selection :: TVar (Maybe Selection)
  -- ^ selection session
  , selectionClient :: TVar (Maybe SelectionClient)
  , seat :: ObjRef Wl_seat
  }

-- | The object implementing t'Wl_data_device_manager'.
newtype WlDataDeviceManager = WlDataDeviceManager {ref :: ObjRef Wl_data_device_manager}

-- | The object implementing t'Wl_shell'.
newtype WlShell = WlShell {ref :: ObjRef Wl_shell}

-- | The object implementing t'Wl_shell_surface'.
newtype WlShellSurface = WlShellSurface {ref :: ObjRef Wl_shell_surface}

-- | The object implementing t'Wl_region'.
data WlRegion = WlRegion {ref :: ObjRef Wl_region, included :: IORef [Rectangle], excluded :: IORef [Rectangle]}

-- | The stacking order of a surface's subsurfaces: those below the surface and those above it.
data SubsurfaceStack = SubsurfaceStack
  { above :: Seq (ObjRef Wl_surface)
  , below :: Seq (ObjRef Wl_surface)
  }
  deriving stock (Eq, Ord)

-- | The committed state of a t'Wl_surface'. Updated by every commit that is applied, which a compositor can
-- react to from an t'EventHandler' for @wl_surface.commit@, as those run after the state is updated.
data SurfaceState = SurfaceState
  { sBuffer :: !(Maybe WlBuffer)
  -- ^ The buffer itself, as the surface keeps showing it after the client destroys it (@wl_surface.attach@).
  , sBufferOffset :: !(Int, Int)
  -- ^ Where the last applied commit put the buffer, relative to the previous buffer.
  , sDamage :: ![Rectangle]
  -- ^ The damage of the last applied commit, in surface coordinates.
  , sDamageBuffer :: ![Rectangle]
  -- ^ The damage of the last applied commit, in buffer coordinates.
  , sCallbacks :: ![ObjRef Wl_callback]
  -- ^ Frame callbacks that were committed and are not done yet.
  , sOpaqueRegion :: !(Maybe (ObjRef Wl_region))
  , sInputRegion :: !(Maybe (ObjRef Wl_region))
  , sBufferScale :: !Int
  , sBufferTransform :: !Enum_wl_output_transform
  , sSubsurfaces :: !SubsurfaceStack
  , sBufferRelease :: !(Maybe (ObjRef Wl_callback))
  -- ^ The release callback of `sBuffer`, from @wl_surface.get_release@.
  }

-- | The object implementing t'Wl_surface'.
data WlSurface = WlSurface
  { ref :: ObjRef Wl_surface
  , pendingState :: IORef ContentUpdate
  , role :: IORef SurfaceRole
  , state :: TVar SurfaceState
  , queue :: TVar (Seq DesyncContentUpdate)
  -- ^ Queue of content updates to be applied, oldest first.
  , extensions :: TVar (Map TypeRep Dynamic)
  -- ^ Field for state added in by other protocols. See `surfaceExtension`.
  , outputs :: IORef [ObjRef Wl_output]
  }

-- | The object implementing t'Wl_subsurface'.
data WlSubsurface = WlSubsurface
  { ref :: ObjRef Wl_subsurface
  , surface :: ObjRef Wl_surface
  , parent :: ObjRef Wl_surface
  , position :: IORef (Int32, Int32)
  , synchronized :: IORef Bool
  }

-- | The object implementing t'Wl_seat'.
newtype WlSeat = WlSeat {ref :: ObjRef Wl_seat}

-- | The object implementing t'Wl_pointer'.
newtype WlPointer = WlPointer {ref :: ObjRef Wl_pointer}

-- | The object implementing t'Wl_keyboard'.
newtype WlKeyboard = WlKeyboard {ref :: ObjRef Wl_keyboard}

-- | The object implementing t'Wl_touch'.
newtype WlTouch = WlTouch {ref :: ObjRef Wl_touch}

-- | A @wl_output.geometry@ event: the output's position, physical size, subpixel layout, make, model and transform.
data OutputGeometry = OutputGeometry {outputPosition :: (Int32, Int32), outputSize :: (Int32, Int32), subpixel :: Enum_wl_output_subpixel, make :: WlText, model :: WlText, outputTransform :: Enum_wl_output_transform}

-- | A @wl_output.mode@ event: the mode's flags, its size in pixels and its refresh rate in mHz.
data OutputMode = OutputMode {outputFlags :: Enum_wl_output_mode, modeWidth :: Int32, modeHeight :: Int32, modeRefresh :: Int32}

-- | What changed about an output since the last @wl_output.done@, which applies it. 'Nothing' for what did not change.
data OutputUpdate = OutputUpdate
  { updateGeometry :: Maybe OutputGeometry
  , updateMode :: Maybe OutputMode
  , updateScale :: Maybe Int32
  , updateName :: Maybe WlText
  , updateDescription :: Maybe WlText
  }

-- | The object implementing t'Wl_output'.
data WlOutput = WlOutput
  { ref :: ObjRef Wl_output
  , outputGeometry :: IORef OutputGeometry
  , outputMode :: IORef OutputMode
  , outputScale :: IORef Int32
  , outputName :: IORef WlText
  , outputDescription :: IORef WlText
  , outputUpdate :: IORef OutputUpdate
  }

-- | The object implementing t'Wl_subcompositor'.
newtype WlSubcompositor = WlSubcompositor {ref :: ObjRef Wl_subcompositor}

-- | The object implementing t'Wl_fixes'.
newtype WlFixes = WlFixes {ref :: ObjRef Wl_fixes}

--- }}}

-- | Enter an object a message creates in this side's object map, built around the reference to it, and give it.
-- An ID that is still in use is a protocol violation, and so is an ID from the peer that skips ahead of the next one it
-- may use, as libwayland enforces.
registerObject :: (Message m, Object o) => m -> TObjectID (IfaceOf o) -> (ObjRef (IfaceOf o) -> o) -> Wayland p o
registerObject msg oid build = do
  ref <- newRef oid
  let obj = build ref
  obj <$ registerSomeObject msg ref (SomeObject obj)

-- | A reference with a generation no object had, for an object about to be registered with `registerSomeObject`.
newRef :: TObjectID a -> Wayland p (ObjRef a)
newRef oid = do
  env <- getConnectionEnv
  atomically $ do
    generation <- readTVar env.generations
    -- Forced, so the counter doesn't become a chain of additions.
    writeTVar env.generations $! generation + 1
    pure $ ObjRef oid generation

-- | `registerObject` for an object of any interface, built around a reference from `newRef`.
registerSomeObject :: (Message m) => m -> ObjRef a -> SomeObject -> Wayland p ()
registerSomeObject msg ref obj = do
  env <- getConnectionEnv
  let oid = toObjectID ref
  checkPeerIDOrder msg oid
  inserted <- atomically $ do
    m <- readTVar env.objects
    if Map.member oid m then pure False else True <$ writeTVar env.objects (Map.insert oid (ref.generation, obj) m)
  unless inserted
    . protocolViolation Unrecoverable msg wlDisplayId Err_invalid_object
    . wlTextLossy
    $ "object ID " <> T.show (fromAnyObjectID oid) <> " is still in use"

-- | The peer may give a new object any ID up to one past the highest it has used, never further.
-- libwayland ends the connection of a peer whose new ID skips ahead so we mark the violation `Unrecoverable`
-- though technically we could recover from it.
--
-- IDs this side allocated are not checked as they are in the other range.`withNewObjectID` keeps them in order.
checkPeerIDOrder :: (Message m) => m -> AnyObjectID -> Wayland p ()
checkPeerIDOrder msg oid = do
  env <- getConnectionEnv
  me <- getPerspective
  let n = fromAnyObjectID oid
  unless (allocatedBy oid == me) $ do
    skipsAhead <- atomicModifyIORef' env.nextPeerID $ \next ->
      if n > next
        then (next, True)
        else (max next (n + 1), False) -- n + 1 might be lower than next with id reuse.
    when skipsAhead
      . protocolViolation Unrecoverable msg wlDisplayId Err_invalid_object
      . wlTextLossy
      $ "new object ID " <> T.show n <> " skips ahead of the next one the peer may use"

-- | Remove an object, for the message that destroys it. It is removed once that message is queued (see
-- `sendOutbox`), so no new object gets its ID before then. Throws t'DestroyedObject' if it is already gone.
-- On a server, for an object the client created, this also puts a @delete_id@ for it in the t`Outbox`.
dropObject :: ObjRef a -> Wayland p Outbox
dropObject ref = do
  env <- getConnectionEnv
  me <- getPerspective
  current <- atomically $ isCurrent env ref
  unless current . throwIO . DestroyedObject $ toObjectID ref
  -- @delete_id@ tells the client it may reuse the ID of an object it created. The server's own IDs aren't the client's
  -- to reuse, and libwayland clients log an error for a @delete_id@ of one.
  let deleteId = outgoingMessage (Event_wl_display_delete_id . fromAnyObjectID $ toObjectID ref) wlDisplayId
  pure . (Outbox [Dropped $ coerce ref] <>) $ if me == Server && allocatedBy (toObjectID ref) == Client then deleteId else mempty

-- | `forwardMessage` followed by `dropObject`, the results put in an t`Outbox`.
-- Most destructor handlers can be implemented in one line by just calling this.
forwardAndDrop :: (Object o, Message m) => o -> m -> Wayland p Outbox
forwardAndDrop obj msg = do
  forwarded <- forwardMessage obj msg
  dropped <- dropObject obj.ref
  pure $ forwarded <> dropped

-- | @mmap@ a shm pool's fd, read/write and shared.
mapShmPool :: (MonadIO m) => Fd -> Int32 -> m ShmMapping
mapShmPool fd size = liftIO $ do
  raw <- mmap nullPtr (fromIntegral size) (protRead <> protWrite) (mkMmapFlags mapShared mempty) fd 0
  ptr <- Concurrent.newForeignPtr raw $ munmap raw (fromIntegral size)
  pure ShmMapping{ptr, size}

-- | `mapShmPool`, reporting a failed @mmap@ as @invalid_fd@ after running the given cleanup.
mapShmPoolOr :: (Message m, ToObjectID o) => m -> o -> Wayland p () -> Fd -> Int32 -> Wayland p ShmMapping
mapShmPoolOr msg o cleanup fd size =
  liftIO (try $ mapShmPool fd size) >>= \case
    Right mapping -> pure mapping
    Left MmapException -> do
      cleanup
      protocolViolation Unrecoverable msg o Enum_wl_shm_error_invalid_fd [wl|mmap failed|]

-- | The parent of a surface with a synchronized subsurface role, whose commits wait for the parent's.
synchronizedParent :: WlSurface -> Wayland p (Maybe WlSurface)
synchronizedParent surface = do
  SurfaceRole role <- readIORef surface.role
  case cast role of
    Nothing -> pure Nothing
    Just (subsurfaceRef :: ObjRef Wl_subsurface) ->
      readObjRef subsurfaceRef >>= \case
        Nothing -> pure Nothing
        Just subsurface -> readIORef subsurface.synchronized >>= bool (pure Nothing) (readObjRef subsurface.parent)

-- | Apply content updates waiting in a surface queue if the constraints hold.
flushContentUpdates :: ConnectionEnv p -> WlSurface -> STM ()
flushContentUpdates env surface =
  readTVar surface.queue >>= \case
    Seq.Empty -> pass
    update@(DesyncContentUpdate cu) Seq.:<| rest -> do
      ready <- updateReady update
      when ready $ do
        writeTVar surface.queue rest
        applyContentUpdate env surface cu
        flushContentUpdates env surface

-- | Whether a committed update can be applied.
-- Checks if its constraints hold and that the sync content updates it depends on can be applied too.
updateReady :: (CommittedUpdate u) => u -> STM Bool
updateReady update = do
  own <- traverse (`checkConstraint` update) (contents update).cuConstraints
  dependencies <- traverse updateReady (contents update).cuSyncUpdates
  pure $ and own && and dependencies

-- | The state of type @a@ another protocol keeps for a surface, like FIFO's barrier.
-- Adds the state if it doesn't already exist. If you only wish to lookup use `lookupSurfaceExtension`
surfaceExtension :: forall a. (Typeable a) => WlSurface -> STM a -> STM a
surfaceExtension surface new =
  lookupSurfaceExtension surface >>= \case
    Just extension -> pure extension
    Nothing -> do
      let key = typeRep $ Proxy @a
      extension <- new
      modifyTVar' surface.extensions $ Map.insert key (toDyn extension)
      pure extension

-- | The state of type @a@ another protocol keeps for a surface, if it made any.
lookupSurfaceExtension :: forall a. (Typeable a) => WlSurface -> STM (Maybe a)
lookupSurfaceExtension surface = do
  let key = typeRep $ Proxy @a
  (fromDynamic <=< Map.lookup key) <$> readTVar surface.extensions

-- | Get the last committed subsurface stack.
lastCommittedStack :: WlSurface -> STM SubsurfaceStack
lastCommittedStack surface = do
  current <- (.sSubsurfaces) <$> readTVar surface.state
  queued <- readTVar surface.queue
  let allUpdates = (\(DesyncContentUpdate cu) -> cu.cuSubsurfaces) <$> queued
  let latestUpdate = Seq.reverse allUpdates & asum
  fromMaybe current latestUpdate & pure

-- | Take the frame callbacks of a surface's state.
takeFrameCallbacks :: WlSurface -> STM [ObjRef Wl_callback]
takeFrameCallbacks surface = stateTVar surface.state $ \s -> (s.sCallbacks, s{sCallbacks = []})

-- | Apply a committed content update to the current state of its surface, then the sync content updates it depends on.
-- All in one transaction, so the surface and its subsurfaces change together.
applyContentUpdate :: ConnectionEnv p -> WlSurface -> ContentUpdate -> STM ()
applyContentUpdate env surface cu = do
  -- A frame callback is dropped once it is done, so the ones a reference still finds are not done yet.
  -- TODO: We shouldn't be using a List for this.
  notDone <- filterM (fmap isJust . readObjRefSTM env) . (.sCallbacks) =<< readTVar surface.state
  modifyTVar' surface.state $ \s ->
    s
      { sBuffer = fromMaybe s.sBuffer cu.cuBuffer
      , sBufferOffset = maybe (0, 0) (bimap fromIntegral fromIntegral) cu.cuOffset
      , sDamage = cu.cuDamage
      , sDamageBuffer = cu.cuDamageBuffer
      , sCallbacks = cu.cuFrameCallbacks <> notDone
      , sOpaqueRegion = fromMaybe s.sOpaqueRegion cu.cuOpaqueRegion
      , sInputRegion = fromMaybe s.sInputRegion cu.cuInputRegion
      , sBufferScale = maybe s.sBufferScale fromIntegral cu.cuBufferScale
      , sBufferTransform = fromMaybe s.sBufferTransform cu.cuBufferTransform
      , sSubsurfaces = fromMaybe s.sSubsurfaces cu.cuSubsurfaces
      , sBufferRelease = if isJust cu.cuBuffer then cu.cuBufferRelease else cu.cuBufferRelease <|> s.sBufferRelease
      }
  sequence_ cu.cuOnApply
  for_ (Map.toList cu.cuSyncUpdates) $ \(childRef, SyncContentUpdate child) ->
    readObjRefSTM env childRef >>= traverse_ (\subsurface -> applyContentUpdate env subsurface child)

-- Interface Implementations {{{
-- WlDisplay {{{
instance Object WlDisplay where
  type IfaceOf WlDisplay = Wl_display
  onEvent obj msg@(Event_wl_display_delete_id dId) = do
    env <- getConnectionEnv
    case mkWlObjectID dId of
      Just oid -> atomically $ do
        modifyTVar' env.objects (Map.delete oid)
        modifyTVar' env.objectHandlers (Map.delete oid)
        zombie <- stateTVar env.zombies $ \zombies -> (Map.member oid zombies, Map.delete oid zombies)
        -- The server is done with an object the client destroyed, so the client may give its ID to a new one.
        when zombie $ modifyTVar' env.freeIDs (oid :)
      Nothing -> protocolViolation Recoverable msg obj Err_invalid_object [wl|delete_id for the null object|]
    forwardMessage obj msg
  onEvent obj msg@(Event_wl_display_error objectId code message) = do
    let err :: Wayland Client ()
        err = throwIO $ ProtocolError (Just objectId) code (Just message)
    onClient err
    forwardMessage obj msg
  onRequest obj msg@(Request_wl_display_sync callbackId) = do
    doneVar <- newTVarIO False
    callbackObj <- registerObject msg callbackId $ \ref -> WlCallback{ref, done = doneVar}
    done <- onServer . emitMsg callbackObj $ Event_wl_callback_done 0
    forwarded <- forwardMessage obj msg
    pure $ done <> forwarded
  onRequest obj msg@(Request_wl_display_get_registry registryId) = do
    registryObj <- registerObject msg registryId WlRegistry
    let advertise = do
          env <- getConnectionEnv
          let entries = zip [0 ..] $ Map.toList env.interfaceTable
          mconcat <$> for entries (\(name, (interface, entry)) -> emitMsg registryObj (Event_wl_registry_global name interface entry.version))
    forwarded <- forwardMessage obj msg
    mconcat <$> sequence [onServer advertise, pure forwarded]

-- }}}

-- WlCallback {{{
instance Object WlCallback where
  type IfaceOf WlCallback = Wl_callback
  onEvent obj msg@(Event_wl_callback_done _) = do
    dropped <- dropObject obj.ref
    atomically $ writeTVar obj.done True
    (<> dropped) <$> forwardMessage obj msg
  onRequest _ = \case {}

-- }}}

-- WlRegistry {{{
instance Object WlRegistry where
  type IfaceOf WlRegistry = Wl_registry
  onEvent obj msg@(Event_wl_registry_global name interface version) = do
    env <- getConnectionEnv
    atomicModifyIORef' env.globals $ \m -> (Map.insert name (interface, version) m, ())
    forwardMessage obj msg
  onEvent obj msg@(Event_wl_registry_global_remove name) = do
    env <- getConnectionEnv
    atomicModifyIORef' env.globals $ \m -> (Map.delete name m, ())
    forwardMessage obj msg

  onRequest obj msg@(Request_wl_registry_bind name (WlNewId requestedIface requestedVersion newId)) = do
    env <- getConnectionEnv
    globals <- readIORef env.globals

    (iface, advertisedVersion) <- Map.lookup name globals & whenNothing $ do
      protocolViolation Unrecoverable msg wlDisplayId Err_invalid_method [wl|wl_registry: bind to a global that was not advertised|]

    unless (iface == requestedIface) $
      protocolViolation Unrecoverable msg wlDisplayId Err_invalid_method [wl|wl_registry: bind with the wrong interface for this global|]

    unless (requestedVersion >= 1) $
      protocolViolation Unrecoverable msg wlDisplayId Err_invalid_method [wl|wl_registry: bind version must be at least 1|]

    unless (requestedVersion <= advertisedVersion) $
      protocolViolation Unrecoverable msg wlDisplayId Err_invalid_method [wl|wl_registry: bind version is higher than what is advertised|]

    entry <- Map.lookup iface env.interfaceTable & whenNothing $ do
      protocolViolation Unrecoverable msg wlDisplayId Err_invalid_method [wl|wl_registry: bind to an unsupported interface|]

    ref <- newRef . TObjectID $ FromClient newId
    registerSomeObject msg ref =<< liftIO (entry.construct $ coerce ref)
    forwardMessage obj msg

-- }}}

-- WlCompositor {{{
instance Global WlCompositor

instance Object WlCompositor where
  type IfaceOf WlCompositor = Wl_compositor
  onRequest obj msg@(Request_wl_compositor_create_surface surfaceId) = do
    build <- do
      role <- newIORef $ SurfaceRole ()
      pendingState <- newIORef mempty
      outputs <- newIORef []
      queue <- newTVarIO Seq.empty
      extensions <- newTVarIO mempty
      state <-
        newTVarIO $
          SurfaceState
            { sBuffer = Nothing
            , sBufferOffset = (0, 0)
            , sDamage = []
            , sDamageBuffer = []
            , sCallbacks = []
            , sOpaqueRegion = Nothing
            , sInputRegion = Nothing
            , sBufferScale = 1
            , sBufferTransform = Enum_wl_output_transform_normal
            , sSubsurfaces = SubsurfaceStack{above = Seq.empty, below = Seq.empty}
            , sBufferRelease = Nothing
            }
      pure $ \ref -> WlSurface{..}
    void $ registerObject msg surfaceId build
    forwardMessage obj msg
  onRequest obj msg@(Request_wl_compositor_create_region regionId) = do
    included <- newIORef []
    excluded <- newIORef []
    void . registerObject msg regionId $ \ref -> WlRegion{..}
    forwardMessage obj msg
  onRequest obj msg@Request_wl_compositor_release =
    forwardAndDrop obj msg

  onEvent _ = \case {}

-- }}}

-- WlShmPool {{{
instance Object WlShmPool where
  type IfaceOf WlShmPool = Wl_shm_pool
  onRequest pool msg@(Request_wl_shm_pool_create_buffer bufId offset width height stride format) = do
    mapping <- readIORef pool.mapping
    -- Only the formats every compositor supports, as sayland advertises no others. Both have 4 bytes per pixel.
    unless (format `elem` [Enum_wl_shm_format_argb8888, Enum_wl_shm_format_xrgb8888])
      . protocolViolation Unrecoverable msg pool Enum_wl_shm_error_invalid_format
      . wlTextLossy
      $ "unsupported format " <> T.show format
    -- The buffer must lie inside the pool, its last row included, so a stride must hold a row of pixels.
    -- In Integer, so it can't overflow.
    let end = toInteger offset + toInteger stride * toInteger height
    when (width <= 0 || height <= 0 || offset < 0 || toInteger stride < 4 * toInteger width || end > toInteger mapping.size)
      . protocolViolation Unrecoverable msg pool Enum_wl_shm_error_invalid_stride
      . wlTextLossy
      $ "invalid buffer: offset " <> T.show offset <> ", " <> T.show width <> "x" <> T.show height <> ", stride " <> T.show stride <> " in a pool of " <> T.show mapping.size <> " bytes"
    identity <- liftIO newUnique
    void . registerObject msg bufId $ \ref ->
      WlBuffer
        { ref
        , width
        , height
        , buffer = Buffer ShmBuffer{mapping, offset, stride, format}
        , identity
        }
    forwardMessage pool msg
  onRequest pool msg@Request_wl_shm_pool_destroy =
    forwardAndDrop pool msg
  onRequest pool msg@(Request_wl_shm_pool_resize size) = do
    current <- readIORef pool.mapping
    when (size < current.size) $ protocolViolation Unrecoverable msg pool Enum_wl_shm_error_invalid_fd [wl|wl_shm_pool.resize: a pool can only grow|]
    -- Only the client owns the backing file, so only it grows it.
    onClient . liftIO . setFdSize pool.fd $ fromIntegral size
    atomicWriteIORef pool.mapping =<< mapShmPoolOr msg pool pass pool.fd size
    forwardMessage pool msg

  onEvent _ = \case {}

-- }}}

-- WlShm {{{
instance Global WlShm where
  global i = WlShm i <$> newIORef []

instance Object WlShm where
  type IfaceOf WlShm = Wl_shm
  onRequest shm msg@(Request_wl_shm_create_pool poolId fd size) = do
    -- Nothing else will close the fd the server was sent if the pool isn't made.
    let closeSentFd = onServer . liftIO $ closeFd fd
    when (size <= 0) $ do
      closeSentFd
      protocolViolation Unrecoverable msg shm Enum_wl_shm_error_invalid_stride [wl|wl_shm.create_pool: the size must be positive|]
    mapping <- newIORef =<< mapShmPoolOr msg shm closeSentFd fd size
    -- On the client the fd belongs to the application.
    onServer . void . liftIO . mkWeakIORef mapping $ closeFd fd
    void . registerObject msg poolId $ \ref -> WlShmPool{ref, fd, mapping}
    forwardMessage shm msg
  onRequest shm msg@Request_wl_shm_release =
    forwardAndDrop shm msg

  onEvent shm msg@(Event_wl_shm_format format) = do
    atomicModifyIORef' shm.formats $ \fs -> (format : fs, ())
    forwardMessage shm msg

-- }}}

-- WlBuffer {{{
instance Object WlBuffer where
  type IfaceOf WlBuffer = Wl_buffer
  onRequest buffer msg@Request_wl_buffer_destroy =
    forwardAndDrop buffer msg

  onEvent buffer msg@Event_wl_buffer_release =
    forwardMessage buffer msg

-- }}}

-- WlDataOffer {{{
instance Object WlDataOffer where
  type IfaceOf WlDataOffer = Wl_data_offer
  onRequest offer msg@(Request_wl_data_offer_accept _ mimetype) = do
    atomicModifyIORef' offer.acceptedMimetypes $ \ms -> (mimetype : ms, ())
    forwardMessage offer msg
  onRequest offer msg@Request_wl_data_offer_receive{} =
    forwardMessage offer msg
  onRequest offer msg@Request_wl_data_offer_destroy =
    forwardAndDrop offer msg
  onRequest offer msg@Request_wl_data_offer_finish =
    forwardMessage offer msg
  onRequest offer msg@(Request_wl_data_offer_set_actions dnd_actions preferred_action) = do
    atomicWriteIORef offer.offerActions dnd_actions
    atomicWriteIORef offer.offerPreferredAction preferred_action
    forwardMessage offer msg

  onEvent offer msg@(Event_wl_data_offer_offer mimetype) = do
    atomicModifyIORef' offer.offeredMimetypes $ \ms -> (mimetype : ms, ())
    forwardMessage offer msg
  onEvent offer msg@(Event_wl_data_offer_source_actions source_actions) = do
    atomicWriteIORef offer.offerSourceActions source_actions
    forwardMessage offer msg
  onEvent offer msg@(Event_wl_data_offer_action dnd_action) = do
    atomicWriteIORef offer.selectedAction dnd_action
    forwardMessage offer msg

-- }}}

-- WlDataSource {{{

-- | Hand a data source over to sayland, which destroys it once the compositor is done with it.
handSourceOver :: Maybe (ObjRef Wl_data_source) -> Wayland Client ()
handSourceOver = traverse_ $ readObjRef >=> traverse_ (\source -> atomically $ writeTVar source.ownedByCompositor True)

-- | Destroy a source the client handed over, now that the compositor is done with it. Sayland owns it, so this is the
-- source's only destroy.
destroyHandedOver :: WlDataSource -> Wayland Client Outbox
destroyHandedOver source = do
  handed <- readTVarIO source.ownedByCompositor
  if handed
    then (outgoingMessage Request_wl_data_source_destroy source.ref <>) <$> dropObject source.ref
    else pure mempty

instance Object WlDataSource where
  type IfaceOf WlDataSource = Wl_data_source
  onRequest source msg@(Request_wl_data_source_offer mimetype) = do
    atomicModifyIORef' source.sourceOfferedMimetypes $ \ms -> (mimetype : ms, ())
    forwardMessage source msg
  onRequest source msg@Request_wl_data_source_destroy = do
    onClient $ do
      handed <- readTVarIO source.ownedByCompositor
      when handed $
        protocolViolation
          Unrecoverable
          msg
          source.ref
          Enum_wl_data_source_error_invalid_source
          [wl|the source was handed over with set_selection or start_drag: sayland destroys it once it is cancelled|]
    forwardAndDrop source msg
  onRequest source msg@(Request_wl_data_source_set_actions dnd_actions) = do
    atomicWriteIORef source.sourceActions dnd_actions
    forwardMessage source msg

  onEvent source msg@(Event_wl_data_source_target mimetype) = do
    atomicWriteIORef source.sourceTargetMimetype mimetype
    forwardMessage source msg
  onEvent source msg@Event_wl_data_source_send{} =
    -- Handling the data from this is for user made EventHandlers.
    forwardMessage source msg
  onEvent source msg@Event_wl_data_source_cancelled = do
    forwarded <- forwardMessage source msg
    destroy <- onClient $ destroyHandedOver source
    pure $ forwarded <> destroy
  onEvent source msg@Event_wl_data_source_dnd_drop_performed =
    forwardMessage source msg
  onEvent source msg@Event_wl_data_source_dnd_finished = do
    forwarded <- forwardMessage source msg
    destroy <- onClient $ destroyHandedOver source
    pure $ forwarded <> destroy
  onEvent source msg@(Event_wl_data_source_action action) = do
    atomicWriteIORef source.sourceSelectedAction action
    forwardMessage source msg

-- }}}

-- WlDataDevice {{{
instance Object WlDataDevice where
  type IfaceOf WlDataDevice = Wl_data_device
  onRequest device msg@(Request_wl_data_device_start_drag source origin icon grabSerial) = do
    let dnd = Dnd{source, origin, icon, grabSerial}
    onClient $ do
      started <- atomically $ readTVar device.dnd >>= maybe (True <$ writeTVar device.dnd (Just dnd)) (const $ pure False)
      unless started $ error "tried starting drag while during one"
      handSourceOver source
    onServer $ do
      maybe (pure Nothing) readObjRef icon >>= \case
        Nothing -> atomically . writeTVar device.dnd $ Just dnd
        Just x -> do
          SurfaceRole role <- readIORef x.role
          case cast role of
            Just () -> do
              atomicWriteIORef x.role $ SurfaceRole $ DndIcon dnd
              atomically . writeTVar device.dnd $ Just dnd
            Nothing -> protocolViolation Unrecoverable msg device Enum_wl_data_device_error_role [wl|start_drag: icon surface already has a role|]
    forwardMessage device msg
  onRequest device msg@(Request_wl_data_device_set_selection source eventSerial) = do
    atomically . writeTVar device.selection $ Just Selection{source, eventSerial}
    onClient $ handSourceOver source
    forwardMessage device msg
  onRequest device msg@Request_wl_data_device_release =
    forwardAndDrop device msg

  onEvent device msg@(Event_wl_data_device_data_offer offerId) = do
    acceptedMimetypes <- newIORef []
    offeredMimetypes <- newIORef []
    offerSourceActions <- newIORef noDndAction
    offerActions <- newIORef noDndAction
    selectedAction <- newIORef noDndAction
    offerPreferredAction <- newIORef noDndAction
    void . registerObject msg offerId $ \ref -> WlDataOffer{ref, offer_data_device = device.ref, ..}
    forwardMessage device msg
  onEvent device msg@(Event_wl_data_device_enter enterSerial target x y offer) = do
    atomically . writeTVar device.dndClient $ Just DndClient{target, dndPosition = (x, y), offer, enterSerial}
    forwardMessage device msg
  onEvent device msg@Event_wl_data_device_leave = do
    atomically $ writeTVar device.dndClient Nothing
    forwardMessage device msg
  onEvent device msg@(Event_wl_data_device_motion _ x y) = do
    moved <- atomically . stateTVar device.dndClient $ \case
      Just session -> (True, Just session{dndPosition = (x, y)})
      Nothing -> (False, Nothing)
    unless moved $ protocolViolation Unrecoverable msg wlDisplayId Err_invalid_method [wl|wl_data_device: motion without enter|]
    forwardMessage device msg
  onEvent device msg@Event_wl_data_device_drop = do
    atomically $ writeTVar device.dndClient Nothing
    forwardMessage device msg
  onEvent device msg@(Event_wl_data_device_selection offer) = do
    atomically . writeTVar device.selectionClient $ Just SelectionClient{offer}
    forwardMessage device msg

-- }}}

-- WlDataDeviceManager {{{
instance Global WlDataDeviceManager

instance Object WlDataDeviceManager where
  type IfaceOf WlDataDeviceManager = Wl_data_device_manager
  onRequest mgr msg@(Request_wl_data_device_manager_create_data_source sourceId) = do
    sourceOfferedMimetypes <- newIORef []
    sourceActions <- newIORef noDndAction
    sourceSelectedAction <- newIORef noDndAction
    sourceTargetMimetype <- newIORef Nothing
    ownedByCompositor <- newTVarIO False
    void . registerObject msg sourceId $ \ref -> WlDataSource{..}
    forwardMessage mgr msg
  onRequest mgr msg@(Request_wl_data_device_manager_get_data_device deviceId seat) = do
    sources <- newIORef []
    offers <- newIORef []
    dnd <- newTVarIO Nothing
    dndClient <- newTVarIO Nothing
    selection <- newTVarIO Nothing
    selectionClient <- newTVarIO Nothing
    void . registerObject msg deviceId $ \ref -> WlDataDevice{..}
    forwardMessage mgr msg
  onRequest mgr msg@Request_wl_data_device_manager_release =
    forwardAndDrop mgr msg

  onEvent _ = \case {}

-- }}}

-- WlShell {{{
instance (Unsatisfiable (Text "wl_shell is deprecated and not implemented. Use xdg_wm_base from xdg-shell instead.")) => Object WlShell where
  type IfaceOf WlShell = Wl_shell

instance (Unsatisfiable (Text "wl_shell is deprecated and not implemented. Use xdg_wm_base from xdg-shell instead.")) => Global WlShell

-- }}}

-- WlShellSurface {{{
instance (Unsatisfiable (Text "wl_shell_surface is deprecated and not implemented. Use xdg_surface from xdg-shell instead.")) => Object WlShellSurface where
  type IfaceOf WlShellSurface = Wl_shell_surface

-- }}}

-- WlSurface {{{
instance Object WlSurface where
  type IfaceOf WlSurface = Wl_surface
  onRequest surface msg@Request_wl_surface_destroy{} =
    forwardAndDrop surface msg
  onRequest surface msg@(Request_wl_surface_attach bufferId x y) = do
    buffer <- for bufferId $ readObjRef >=> maybe (protocolViolation Unrecoverable msg wlDisplayId Err_invalid_object [wl|wl_surface: attach of a buffer that does not exist|]) pure
    atomicModifyIORef' surface.pendingState $ \s -> (s{cuBuffer = Just buffer, cuOffset = Just (x, y)}, ())
    forwardMessage surface msg
  onRequest surface msg@(Request_wl_surface_damage x y w h) = do
    onClient $ logDebug "New clients should not use this request (wl_surface.damage). Instead damage can be posted with wl_surface.damage_buffer which uses buffer coordinates instead of surface coordinates."
    atomicModifyIORef' surface.pendingState $ \s -> (s{cuDamage = Rectangle{position = (x, y), size = (w, h)} : s.cuDamage}, ())
    forwardMessage surface msg
  onRequest surface msg@(Request_wl_surface_frame cb) = do
    done <- newTVarIO False
    callback <- registerObject msg cb $ \ref -> WlCallback{ref, done}
    atomicModifyIORef' surface.pendingState $ \s -> (s{cuFrameCallbacks = callback.ref : s.cuFrameCallbacks}, ())
    forwardMessage surface msg
  onRequest surface msg@(Request_wl_surface_set_opaque_region region) = do
    atomicModifyIORef' surface.pendingState $ \s -> (s{cuOpaqueRegion = Just region}, ())
    forwardMessage surface msg
  onRequest surface msg@(Request_wl_surface_set_input_region region) = do
    atomicModifyIORef' surface.pendingState $ \s -> (s{cuInputRegion = Just region}, ())
    forwardMessage surface msg
  onRequest surface msg@(Request_wl_surface_set_buffer_transform transform) = do
    atomicModifyIORef' surface.pendingState $ \s -> (s{cuBufferTransform = Just transform}, ())
    forwardMessage surface msg
  onRequest surface msg@(Request_wl_surface_set_buffer_scale scale) = do
    atomicModifyIORef' surface.pendingState $ \s -> (s{cuBufferScale = Just scale}, ())
    forwardMessage surface msg
  onRequest surface msg@(Request_wl_surface_damage_buffer x y w h) = do
    atomicModifyIORef' surface.pendingState $ \s -> (s{cuDamageBuffer = Rectangle{position = (x, y), size = (w, h)} : s.cuDamageBuffer}, ())
    forwardMessage surface msg
  onRequest surface msg@(Request_wl_surface_offset x y) = do
    atomicModifyIORef' surface.pendingState $ \s -> (s{cuOffset = Just (x, y)}, ())
    forwardMessage surface msg
  onRequest surface msg@(Request_wl_surface_get_release release) = do
    done <- newTVarIO False
    callback <- registerObject msg release $ \ref -> WlCallback{ref, done}
    atomicModifyIORef' surface.pendingState $ \s -> (s{cuBufferRelease = Just callback.ref}, ())
    forwardMessage surface msg
  onRequest surface msg@Request_wl_surface_commit{} = do
    cu <- liftIO $ atomicSwapIORef surface.pendingState mempty
    synchronizedParent surface >>= \case
      Just parent -> atomicModifyIORef' parent.pendingState $ \s ->
        (s{cuSyncUpdates = Map.insertWith (flip (<>)) surface.ref (SyncContentUpdate cu) s.cuSyncUpdates}, ())
      Nothing -> do
        env <- getConnectionEnv
        -- Because the compositor decides when an update is applied
        -- tracking a queue for the client doesn't make sense.
        onClient . atomically $ applyContentUpdate env surface cu
        onServer . atomically $ modifyTVar' surface.queue (Seq.|> DesyncContentUpdate cu) >> flushContentUpdates env surface
    forwardMessage surface msg

  onEvent surface msg@(Event_wl_surface_enter output) = do
    atomicModifyIORef' surface.outputs $ \os -> (output : os, ())
    forwardMessage surface msg
  onEvent surface msg@(Event_wl_surface_leave output) = do
    atomicModifyIORef' surface.outputs $ \os -> (filter (/= output) os, ())
    forwardMessage surface msg
  onEvent surface msg = do
    stub surface msg
    forwardMessage surface msg

-- }}}

-- WlSeat {{{
instance Global WlSeat

instance Object WlSeat where
  type IfaceOf WlSeat = Wl_seat
  onRequest seat msg@(Request_wl_seat_get_pointer pointerId) = do
    void $ registerObject msg pointerId WlPointer
    forwardMessage seat msg
  onRequest seat msg@(Request_wl_seat_get_keyboard keyboardId) = do
    void $ registerObject msg keyboardId WlKeyboard
    forwardMessage seat msg
  onRequest seat msg@(Request_wl_seat_get_touch touchId) = do
    void $ registerObject msg touchId WlTouch
    forwardMessage seat msg
  onRequest seat msg@Request_wl_seat_release{} =
    forwardAndDrop seat msg

  onEvent seat msg = do
    stub seat msg
    forwardMessage seat msg

-- }}}

-- WlPointer {{{
instance Object WlPointer where
  type IfaceOf WlPointer = Wl_pointer
  onRequest obj msg@Request_wl_pointer_set_cursor{} = do
    stub obj msg
    forwardMessage obj msg
  onRequest obj msg@Request_wl_pointer_release{} =
    forwardAndDrop obj msg

  onEvent obj msg = do
    case msg of
      Event_wl_pointer_enter{} -> pass
      Event_wl_pointer_leave{} -> pass
      Event_wl_pointer_motion{} -> pass
      Event_wl_pointer_button{} -> pass
      Event_wl_pointer_axis{} -> pass
      Event_wl_pointer_frame{} -> pass
      Event_wl_pointer_axis_source{} -> pass
      Event_wl_pointer_axis_stop{} -> pass
      Event_wl_pointer_axis_discrete{} -> pass
      Event_wl_pointer_axis_value120{} -> pass
      Event_wl_pointer_axis_relative_direction{} -> pass
    forwardMessage obj msg

-- }}}

-- WlKeyboard {{{

instance Object WlKeyboard where
  type IfaceOf WlKeyboard = Wl_keyboard
  onRequest obj msg@Request_wl_keyboard_release{} =
    forwardAndDrop obj msg

  onEvent obj msg = do
    case msg of
      Event_wl_keyboard_keymap{} -> pass
      Event_wl_keyboard_enter{} -> pass
      Event_wl_keyboard_leave{} -> pass
      Event_wl_keyboard_key{} -> pass
      Event_wl_keyboard_modifiers{} -> pass
      Event_wl_keyboard_repeat_info{} -> pass
    forwardMessage obj msg

-- }}}

-- WlTouch {{{
instance Object WlTouch where
  type IfaceOf WlTouch = Wl_touch
  onRequest obj msg@Request_wl_touch_release{} =
    forwardAndDrop obj msg

  onEvent obj msg = do
    case msg of
      Event_wl_touch_down{} -> pass
      Event_wl_touch_up{} -> pass
      Event_wl_touch_motion{} -> pass
      Event_wl_touch_frame{} -> pass
      Event_wl_touch_cancel{} -> pass
      Event_wl_touch_shape{} -> pass
      Event_wl_touch_orientation{} -> pass
    forwardMessage obj msg

-- }}}

-- WlOutput {{{
instance Global WlOutput where
  global ref = do
    outputGeometry <- newIORef OutputGeometry{outputPosition = (0, 0), outputSize = (0, 0), subpixel = Enum_wl_output_subpixel_horizontal_rgb, make = mempty, model = mempty, outputTransform = Enum_wl_output_transform_normal}
    outputMode <- newIORef OutputMode{outputFlags = Enum_wl_output_mode{mode_current = False, mode_preferred = False}, modeWidth = 0, modeHeight = 0, modeRefresh = 0}
    outputScale <- newIORef 1
    outputName <- newIORef mempty
    outputDescription <- newIORef mempty
    outputUpdate <- newIORef $ OutputUpdate Nothing Nothing Nothing Nothing Nothing
    pure WlOutput{..}

instance Object WlOutput where
  type IfaceOf WlOutput = Wl_output
  onRequest obj msg@Request_wl_output_release{} =
    forwardAndDrop obj msg

  onEvent obj msg@(Event_wl_output_geometry x y width height subpixel make model outputTransform) = do
    atomicModifyIORef' obj.outputUpdate $ \u -> (u{updateGeometry = Just OutputGeometry{outputPosition = (x, y), outputSize = (width, height), subpixel, make, model, outputTransform}}, ())
    forwardMessage obj msg
  onEvent obj msg@(Event_wl_output_mode outputFlags modeWidth modeHeight modeRefresh) = do
    atomicModifyIORef' obj.outputUpdate $ \u -> (u{updateMode = Just OutputMode{outputFlags, modeWidth, modeHeight, modeRefresh}}, ())
    forwardMessage obj msg
  onEvent obj msg@Event_wl_output_done = do
    update <- readIORef obj.outputUpdate
    for_ update.updateGeometry $ atomicWriteIORef obj.outputGeometry
    for_ update.updateMode $ atomicWriteIORef obj.outputMode
    for_ update.updateScale $ atomicWriteIORef obj.outputScale
    for_ update.updateName $ atomicWriteIORef obj.outputName
    for_ update.updateDescription $ atomicWriteIORef obj.outputDescription
    forwardMessage obj msg
  onEvent obj msg@(Event_wl_output_scale factor) = do
    atomicModifyIORef' obj.outputUpdate $ \u -> (u{updateScale = Just factor}, ())
    forwardMessage obj msg
  onEvent obj msg@(Event_wl_output_name name) = do
    atomicModifyIORef' obj.outputUpdate $ \u -> (u{updateName = Just name}, ())
    forwardMessage obj msg
  onEvent obj msg@(Event_wl_output_description description) = do
    atomicModifyIORef' obj.outputUpdate $ \u -> (u{updateDescription = Just description}, ())
    forwardMessage obj msg

-- }}}

-- WlRegion {{{
instance Object WlRegion where
  type IfaceOf WlRegion = Wl_region
  onRequest obj msg@Request_wl_region_destroy{} =
    forwardAndDrop obj msg
  onRequest obj msg@(Request_wl_region_add x y w h) = do
    atomicModifyIORef' obj.included $ \rs -> (Rectangle{position = (x, y), size = (w, h)} : rs, ())
    forwardMessage obj msg
  onRequest obj msg@(Request_wl_region_subtract x y w h) = do
    atomicModifyIORef' obj.excluded $ \rs -> (Rectangle{position = (x, y), size = (w, h)} : rs, ())
    forwardMessage obj msg

  onEvent _ = \case {}

-- }}}

-- WlSubcompositor {{{
instance Global WlSubcompositor

instance Object WlSubcompositor where
  type IfaceOf WlSubcompositor = Wl_subcompositor
  onRequest subcompositor msg@Request_wl_subcompositor_destroy =
    forwardAndDrop subcompositor msg
  onRequest subcompositor msg@(Request_wl_subcompositor_get_subsurface subsurfaceId surfaceRef parent) = do
    surface <-
      readObjRef surfaceRef >>= \case
        Nothing -> protocolViolation Unrecoverable msg subcompositor Enum_wl_subcompositor_error_bad_surface [wl|could not find surface|]
        Just surface -> pure surface
    SurfaceRole role <- readIORef surface.role
    case cast role of
      Just () -> pass
      Nothing -> protocolViolation Unrecoverable msg subcompositor Enum_wl_subcompositor_error_bad_surface [wl|surface already has a role assigned|]
    position <- newIORef (0, 0)
    synchronized <- newIORef True
    subsurface <- registerObject msg subsurfaceId $ \ref -> WlSubsurface{ref, surface = surfaceRef, parent, position, synchronized}
    atomicWriteIORef surface.role $ SurfaceRole subsurface.ref
    forwardMessage subcompositor msg

  onEvent _ = \case {}

-- }}}

-- WlSubsurface {{{
instance Object WlSubsurface where
  type IfaceOf WlSubsurface = Wl_subsurface
  onRequest subsurface msg@Request_wl_subsurface_destroy = do
    surfaceObj' <- readObjRef subsurface.surface
    case surfaceObj' of
      Just surfaceObj -> atomicWriteIORef surfaceObj.role $ SurfaceRole ()
      Nothing -> pass
    parentObj' <- readObjRef subsurface.parent
    case parentObj' of
      Just parentObj -> do
        atomicWriteIORef parentObj.role $ SurfaceRole ()
        let remove stack = stack{above = Seq.filter (/= subsurface.surface) stack.above, below = Seq.filter (/= subsurface.surface) stack.below}
        atomically $ do
          modifyTVar' parentObj.state $ \s -> s{sSubsurfaces = remove s.sSubsurfaces}
          -- An update still waiting in the queue would bring the subsurface back once applied.
          modifyTVar' parentObj.queue . fmap $ \(DesyncContentUpdate cu) -> DesyncContentUpdate cu{cuSubsurfaces = remove <$> cu.cuSubsurfaces}
      Nothing -> pass
    forwardAndDrop subsurface msg
  onRequest subsurface msg@(Request_wl_subsurface_set_position x y) = do
    atomicWriteIORef subsurface.position (x, y)
    forwardMessage subsurface msg
  onRequest subsurface msg@(Request_wl_subsurface_place_below sibling) = do
    parentSurface' <- readObjRef subsurface.parent
    case parentSurface' of
      Nothing -> protocolViolation Unrecoverable msg subsurface.ref Enum_wl_subsurface_error_bad_surface [wl|invalid parent surface|]
      Just parentSurface -> do
        committed <- atomically $ lastCommittedStack parentSurface
        b <- atomicModifyIORef' parentSurface.pendingState $ \s ->
          let stack = fromMaybe committed s.cuSubsurfaces
              joint = stack.below <> stack.above
              (before, after) = Seq.breakl (== sibling) joint
              joint2 = (before Seq.|> subsurface.surface) <> after
              (below, above) = Seq.breakl (== subsurface.parent) joint2
           in bool (s{cuSubsurfaces = Just SubsurfaceStack{below, above}}, True) (s, False) (after == Seq.empty)
        unless b $ protocolViolation Unrecoverable msg subsurface.ref Enum_wl_subsurface_error_bad_surface [wl|wl_surface is not a sibling or the parent|]
    forwardMessage subsurface msg
  onRequest subsurface msg@(Request_wl_subsurface_place_above sibling) = do
    parentSurface' <- readObjRef subsurface.parent
    case parentSurface' of
      Nothing -> protocolViolation Unrecoverable msg subsurface.ref Enum_wl_subsurface_error_bad_surface [wl|invalid parent surface|]
      Just parentSurface -> do
        committed <- atomically $ lastCommittedStack parentSurface
        b <- atomicModifyIORef' parentSurface.pendingState $ \s ->
          let stack = fromMaybe committed s.cuSubsurfaces
           in case Seq.breakl (== sibling) (stack.below <> stack.above) of
                (before, found Seq.:<| after) ->
                  let (below, above) = Seq.breakl (== subsurface.parent) ((before Seq.|> found Seq.|> subsurface.surface) <> after)
                   in (s{cuSubsurfaces = Just SubsurfaceStack{below, above}}, True)
                (_, Seq.Empty) -> (s, False)
        unless b $ protocolViolation Unrecoverable msg subsurface.ref Enum_wl_subsurface_error_bad_surface [wl|wl_surface is not a sibling or the parent|]
    forwardMessage subsurface msg
  onRequest subsurface msg@Request_wl_subsurface_set_sync = do
    atomicWriteIORef subsurface.synchronized True
    forwardMessage subsurface msg
  onRequest subsurface msg@Request_wl_subsurface_set_desync = do
    atomicWriteIORef subsurface.synchronized False
    forwardMessage subsurface msg

  onEvent _ = \case {}

-- }}}

-- WlFixes {{{
instance Global WlFixes

instance Object WlFixes where
  type IfaceOf WlFixes = Wl_fixes
  onRequest fixes msg@Request_wl_fixes_destroy{} =
    forwardAndDrop fixes msg
  onRequest fixes msg@(Request_wl_fixes_destroy_registry registry) = do
    forwarded <- forwardMessage fixes msg
    dropped <- dropObject registry -- registry, not fixes is dropped so `forwardAndDrop can't be used.
    pure $ forwarded <> dropped

  onEvent _ = \case {}

-- }}}

-- Wrapper Functions, for QoL {{{

-- | Wait until the compositor has handled every request sent before this, like libwayland's @wl_display_roundtrip@.
-- The event loop must be running in another thread, as it delivers the reply.
roundtrip :: Wayland Client ()
roundtrip = do
  callback <- newObject (WlDisplay wlDisplayId) #sync
  atomically $ readTVar callback.done >>= check

-- | Bind the first advertised global of an interface, like @bindToInterface Wl_seat@. Throws t'MissingGlobal' if the global isn't advertised.
-- **This function does not check if all global announcements have arrived**! You probably want to use `roundtrip` beforehand.
-- That will make the server confirm when its done sending globals.
-- Use `tryBindToInterface` for a version returning Maybe instead of throwing.
bindToInterface :: forall i -> forall o. (Global o, IfaceOf o ~ i) => WlRegistry -> Wayland Client o
bindToInterface i registry =
  tryBindToInterface i registry
    >>= maybe (throwIO . MissingGlobal $ getInterfaceName (Proxy @i)) pure

-- | Like `bindToInterface`. But returns 'Nothing' if the global isn't advertised.
tryBindToInterface :: forall i -> forall o. (Global o, IfaceOf o ~ i) => WlRegistry -> Wayland Client (Maybe o)
tryBindToInterface i registry = do
  let targetIface = getInterfaceName (Proxy @i)
  logInfo $ "binding to " <> show targetIface
  env <- getConnectionEnv
  globals :: Map GlobalName (WlText, Word32) <- readIORef env.globals
  let matchingIfaces = [(name, ver) | (name, (advertisedIface, ver)) <- Map.toList globals, advertisedIface == targetIface]
  case matchingIfaces of
    [] -> pure Nothing
    (name, advertisedVersion) : _ -> do
      let negotiatedVersion = min advertisedVersion $ getInterfaceVersion (Proxy @i)
      fmap Just . withNewObjectID $ \oid -> do
        outbox <- emitMsg registry (Request_wl_registry_bind name (WlNewId targetIface negotiatedVersion oid))
        bound <- getInterface (TObjectID $ FromClient oid) >>= maybe (error "sayland bug: bind did not register the global") pure
        bound <$ sendOutbox outbox

-- }}}
-- }}}

-- | The implemented globals of the @wayland@ protocol, to advertise and bind.
waylandTable :: ProtocolTable
waylandTable = globalTable (Globals_wayland `Without` Wl_shell)

-- vim: foldmethod=marker
