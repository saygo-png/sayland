{-# LANGUAGE QuasiQuotes #-}

-- | Description : A compositor and a client from this library, talking over a real socket.
module Integration (tests) where

import Control.Concurrent (ThreadId, forkFinally, forkIO, killThread, threadDelay)
import Control.Concurrent.STM (check)
import Control.Exception (IOException, bracket, bracket_, try)
import Data.ByteString qualified as BS
import Data.Map qualified as Map
import Data.Typeable (cast)
import Foreign (castPtr, peekArray, withForeignPtr)
import GHC.IO.Handle (hClose, hFlush)
import Network.Socket (ShutdownCmd (ShutdownBoth), shutdown)
import Relude hiding (hFlush)
import Sayland
import Sayland.Internal.Core (TObjectID (..), closeConnection, getConnectionEnv, queueRawMessage, sendMessage, sendOutbox)
import System.Directory (createDirectory, getTemporaryDirectory, removeDirectoryRecursive)
import System.Mem (performMajorGC)
import System.Posix (FdOption (CloseOnExec), FileID, ShmOpenFlags (..), closeFd, createPipe, dup, fdToHandle, fileID, getFdStatus, ownerReadMode, ownerWriteMode, queryFdOption, setFdSize, shmOpen, shmUnlink, unionFileModes)
import System.Random (randomIO)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit
import Utils

tests :: TestTree
tests =
  testGroup
    "Integration"
    [ testCase "the client binds globals the compositor advertises" bindsGlobals
    , testCase "a file descriptor reaches the compositor with its request" passesFd
    , testCase "the compositor's copy of a received fd is close-on-exec" receivedFdCloexec
    , testCase "the compositor closes a pool's fd once the pool is destroyed, while its buffers live on" closesPoolFd
    , testCase "the compositor closes a pool's fd once its client disconnects" closesPoolFdOnDisconnect
    , testCase "a buffer keeps its pixels after its pool is destroyed" bufferOutlivesPool
    , testCase "the compositor rejects a buffer that runs past the end of its pool" rejectsBufferPastPool
    , testCase "the compositor rejects a stride too small for a row of the buffer's pixels" rejectsShortStride
    , testCase "the compositor rejects a buffer in a format it does not advertise" rejectsUnadvertisedFormat
    , testCase "the compositor rejects shrinking a pool" rejectsShrinkingPool
    , testCase "the compositor rejects a pool of size 0" rejectsEmptyPool
    , testCase "the compositor rejects a pool whose fd can't be mapped" rejectsUnmappableFd
    , testCase "dmabuf planes may use any modifier, as long as it is the same one" dmabufModifiers
    , testCase "a drag-and-drop motion without an enter ends the client's connection" rejectsMotionWithoutEnter
    , testCase "threads setting the selection at once don't deadlock" concurrentSelections
    , testCase "fds sent ahead of their messages go to those messages in order" fdsAheadOfMessages
    , testCase "the client reads the dmabuf format table the compositor sends" readsFormatTable
    , testCase "the fds of an event for a destroyed object don't go to the next event" zombieEventFds
    , testCase "the client keeps no zombie of an object the compositor created" noZombieOfServerObject
    , testCase "the compositor sends no delete_id for an object it created" noDeleteIdForServerObject
    , testCase "a request the client rejects is never sent" rejectsOwnRequest
    , testCase "the compositor reports a protocol violation to the client" reportsViolation
    , testCase "the compositor reports a malformed message to the client" reportsMalformed
    , testCase "a message larger than the maximum is never sent" refusesLargeMessage
    , testCase "a request creating an object that is too large to send leaves its ID free" refusedNewObjectFreesID
    , testCase "Client and Server IDs don't collide" serverIDsDoNotCollide
    , testCase "the compositor rejects an ID that is still in use" rejectsReusedID
    , testCase "the compositor rejects a message to an object that does not exist" rejectsUnknownObject
    , testCase "the compositor rejects a new ID that skips ahead" rejectsSkippedID
    , testCase "the client reuses the ID of an object the compositor deleted, and a reference to it finds nothing" reusesClientID
    , testCase "the compositor reuses the ID of an object the client destroyed" reusesCompositorID
    , testCase "a message to or naming a destroyed object is not sent, even once its ID is reused" refusesDestroyedObject
    , testCase "an event for an object the client destroys while handling it is ignored, with no reply" ignoresEventDestroyedMeanwhile
    , testCase "new IDs reach the compositor in order when threads create objects at once" concurrentNewIDs
    , testCase "a commit applies the pending state" commitAppliesState
    , testCase "a surface keeps one extension per type" surfaceExtensions
    , testCase "a synchronized subsurface's commits wait for its parent's" syncedSubsurfaceWaits
    , testCase "a synchronized subsurface's commits are merged in the order they were committed" syncedCommitsMergeInOrder
    , testCase "nested synchronized subsurfaces' commits are merged in order and applied with the outermost parent" nestedSyncedCommitsMerge
    , testCase "a desynchronized subsurface's commits are applied right away" desyncedSubsurfaceApplies
    , testCase "an update waits on the compositor until its constraints hold" constrainedUpdateWaits
    , testCase "a synchronized subsurface's constraints hold back its parent's update" syncedConstraintsHoldParent
    , testCase "a fifo barrier holds the updates that wait for it until the compositor clears it" fifoBarrierHolds
    , testCase "a synchronized subsurface ignores wait_barrier" syncedSubsurfaceIgnoresFifo
    , testCase "the compositor rejects a second fifo object for a surface" rejectsSecondFifo
    , testCase "a layer surface's state changes with the next commit of its surface" layerStateAppliesOnCommit
    , testCase "a layer surface keeps the configure events it gets until they are acked" layerConfigureAck
    , testCase "a closed layer surface has to answer that it is closed" layerClosed
    , testCase "an object's event handler gets the event's arguments, and goes away with the object" objectEventHandler
    , testCase "an any-object handler runs on the messages of its type to every object" anyObjectHandlerWithID
    , testCase "the compositor rejects a layer surface for a surface that already has a role" rejectsSecondLayerSurface
    , testCase "withEventLoop returns what the client returns" eventLoopReturns
    , testCase "withEventLoop throws the event loop's error to the client" eventLoopThrows
    , testCase "untilDisconnected returns when the compositor hangs up" untilDisconnectedReturns
    ]

table :: ProtocolTable
table = waylandTable <> xdg_shellTable <> fifo_v1Table <> linux_dmabuf_v1Table <> wlr_layer_shell_unstable_v1Table

-- | The client binds some globals. The objects it then creates exist on the compositor too.
bindsGlobals :: Assertion
bindsGlobals = withSession $ \s -> do
  ClientEnv env <- ask
  advertised <- fmap fst . Map.elems <$> readIORef env.globals
  liftIO $ sort advertised @?= sort (fst <$> table)
  shm <- bindToInterface Wl_shm s.registry
  wl_compositor <- bindToInterface Wl_compositor s.registry
  surface <- newObject wl_compositor #create_surface
  roundtrip
  liftIO $ do
    compositorObject s shm.ref >>= assertBool "the compositor has no wl_shm" . isJust
    compositorObject s surface.ref >>= assertBool "the compositor has no wl_surface" . isJust

-- | A pool's fd is sent alongside @create_pool@. The compositor maps the same memory the client writes.
passesFd :: Assertion
passesFd = withSession $ \s -> do
  shm <- bindToInterface Wl_shm s.registry
  n :: Word32 <- liftIO randomIO
  let name = "sayland-test-" <> show n
      size = 64 :: Int
      pixels = fromIntegral <$> [1 .. size] :: [Word8]
      sharedMemory = shmOpen name (ShmOpenFlags True True False True) (unionFileModes ownerReadMode ownerWriteMode)
  ClientEnv env <- ask
  liftIO . bracket sharedMemory (const $ shmUnlink name) $ \fd -> usingReaderT (ClientEnv env) $ do
    liftIO $ setFdSize fd (fromIntegral size)
    pool <- newObject shm $ #create_pool fd (fromIntegral size)
    handle <- liftIO $ fdToHandle fd
    liftIO $ BS.hPut handle (BS.pack pixels) >> hFlush handle
    roundtrip
    compositorPool <- liftIO $ compositorObject s pool.ref
    case compositorPool of
      Nothing -> liftIO $ assertFailure "the compositor has no wl_shm_pool"
      Just (WlShmPool{mapping}) -> do
        ShmMapping{ptr} <- readIORef mapping
        liftIO $ withForeignPtr ptr (peekArray size . castPtr) >>= (@?= pixels)

-- | The compositor closes a pool's fd once the pool is destroyed, even while its buffers live on.
closesPoolFd :: Assertion
closesPoolFd = withSession $ \s -> withSharedMemory [1 .. 64] $ \fd -> do
  shm <- bindToInterface Wl_shm s.registry
  pool <- newObject shm $ #create_pool fd 64
  _buffer <- newObject pool $ #create_buffer 0 4 4 16 #argb8888
  roundtrip
  (compositorFd, file) <- compositorPoolFd s pool
  sendMsg pool #destroy
  roundtrip
  liftIO $ afterGC "the compositor did not close the pool's fd" (fdClosed compositorFd file)

-- | The compositor frees what a client's objects held once the client disconnects, like a pool's fd.
closesPoolFdOnDisconnect :: Assertion
closesPoolFdOnDisconnect = withSession $ \s -> withSharedMemory [1 .. 64] $ \fd -> do
  shm <- bindToInterface Wl_shm s.registry
  pool <- newObject shm $ #create_pool fd 64
  _buffer <- newObject pool $ #create_buffer 0 4 4 16 #argb8888
  roundtrip
  (compositorFd, file) <- compositorPoolFd s pool
  ClientEnv client <- ask
  liftIO $ closeConnection client
  -- Not waiting for the compositor to drop the client from its map: reading the map would hide a leak through it.
  liftIO $ afterGC "the compositor did not close the pool's fd" (fdClosed compositorFd file)

-- | The compositor's copy of a pool's fd, and the file it is open on.
compositorPoolFd :: Session -> WlShmPool -> Wayland Client (Fd, FileID)
compositorPoolFd s pool =
  liftIO (compositorObject s pool.ref) >>= \case
    Nothing -> liftIO $ assertFailure "the compositor has no wl_shm_pool"
    Just WlShmPool{fd} -> liftIO $ (fd,) . fileID <$> getFdStatus fd

-- | Whether the fd is closed, or closed and its number reused for another file.
fdClosed :: Fd -> FileID -> IO Bool
fdClosed fd file = either (\(_ :: IOException) -> True) ((/= file) . fileID) <$> try (getFdStatus fd)

-- | Received fds don't leak into programs the compositor starts.
receivedFdCloexec :: Assertion
receivedFdCloexec = withSession $ \s -> withSharedMemory [1 .. 64] $ \fd -> do
  shm <- bindToInterface Wl_shm s.registry
  pool <- newObject shm $ #create_pool fd 64
  roundtrip
  (compositorFd, _) <- compositorPoolFd s pool
  liftIO $ queryFdOption compositorFd CloseOnExec >>= assertBool "the compositor's fd is not close-on-exec"

-- | Destroying a pool does not unmap the memory of its buffers.
bufferOutlivesPool :: Assertion
bufferOutlivesPool = withSession $ \s -> withSharedMemory pixels $ \fd -> do
  shm <- bindToInterface Wl_shm s.registry
  pool <- newObject shm $ #create_pool fd (fromIntegral $ length pixels)
  buffer <- newObject pool $ #create_buffer 0 4 4 16 #argb8888
  sendMsg pool #destroy
  roundtrip
  liftIO performMajorGC
  liftIO (compositorObject s buffer.ref) >>= \case
    Just WlBuffer{buffer = Buffer b}
      | Just ShmBuffer{mapping = ShmMapping{ptr}} <- cast b ->
          liftIO $ withForeignPtr ptr (peekArray (length pixels) . castPtr) >>= (@?= pixels)
    _ -> liftIO $ assertFailure "the compositor has no shm wl_buffer"
  where
    pixels = [1 .. 64] :: [Word8]

-- | One @create_pool@ carries the fds of the next ones too, which then carry none. Each pool still gets its own file.
fdsAheadOfMessages :: Assertion
fdsAheadOfMessages = withSession $ \s -> do
  shm <- bindToInterface Wl_shm s.registry
  env <- ask
  liftIO . bracket (replicateM 100 sharedMemory) (mapM_ closeFd) $ \fds -> usingReaderT env $ do
    pools <- replicateM (length fds) newObjectID
    for_ (zip pools (fds : repeat [])) $ \(pool, carried) ->
      queueRawMessage (toObjectID shm.ref) 0 (putObjectID pool >> mapM_ (putWlFd . WlFd) carried >> putWlInt 64)
    roundtrip
    for_ (zip pools fds) $ \(pool, fd) -> liftIO $ do
      file <- fileID <$> getFdStatus fd
      asCompositor s (getInterface . TObjectID $ FromClient pool) >>= \case
        Just WlShmPool{fd = compositorFd} -> (fileID <$> getFdStatus compositorFd) >>= (@?= file)
        Nothing -> assertFailure "the compositor has no wl_shm_pool"
  where
    sharedMemory = do
      n :: Word32 <- randomIO
      let name = "sayland-test-" <> show n
      fd <- shmOpen name (ShmOpenFlags True True False True) (unionFileModes ownerReadMode ownerWriteMode)
      shmUnlink name
      setFdSize fd 64
      pure fd

-- | The client reads the table it is sent into its feedback state.
readsFormatTable :: Assertion
readsFormatTable = withSession $ \s -> withSharedMemory (formatTable formats) $ \fd -> do
  dmabuf <- bindToInterface Zwp_linux_dmabuf_v1 s.registry
  feedback <- newObject dmabuf #get_default_feedback
  roundtrip
  liftIO
    . asCompositor s
    $ getInterface feedback.ref.refID
    >>= \case
      Nothing -> liftIO $ assertFailure "the compositor has no zwp_linux_dmabuf_feedback_v1"
      Just compositorFeedback -> do
        sendMsg compositorFeedback $ Event_zwp_linux_dmabuf_feedback_v1_format_table fd (fromIntegral $ 16 * length formats)
        sendMsg compositorFeedback Event_zwp_linux_dmabuf_feedback_v1_done
  roundtrip
  received <- readIORef feedback.feedbackState
  liftIO $ received.formatTable @?= formats
  where
    formats :: [(Word32, Word64)] = [(0x34325241, 0), (0x34325258, 0x00ff_ffff_ffff_ffff)]

-- | The compositor sends a format table to a feedback object the client has destroyed, then one to a live one, as it
-- would if it had not read the destroy yet. The live one must get its own table, not the destroyed one's.
-- The compositor queues its events at once, and the client destroys the object on reading the first, so the events
-- are sent before the destroy arrives and read after it is sent.
zombieEventFds :: Assertion
zombieEventFds = withSession $ \s -> withSharedMemory (formatTable stale) $ \staleFd -> withSharedMemory (formatTable fresh) $ \freshFd -> do
  dmabuf <- bindToInterface Zwp_linux_dmabuf_v1 s.registry
  destroyed <- newObject dmabuf #get_default_feedback
  live <- newObject dmabuf #get_default_feedback
  roundtrip
  let compositorFeedback feedback =
        liftIO . asCompositor s $ getInterface feedback.ref.refID >>= maybe (liftIO $ assertFailure "the compositor has no feedback") pure
  compositorDestroyed <- compositorFeedback destroyed
  compositorLive <- compositorFeedback live
  env <- getConnectionEnv
  modifyIORef env.eventHandlers . (:) . HandleBefore $ \_ -> \case
    Event_zwp_linux_dmabuf_feedback_v1_tranche_done -> sendMsg destroyed #destroy
    _ -> pass
  liftIO
    . asCompositor s
    $ sendOutbox
    . mconcat
    =<< sequence
      [ emitMsg compositorLive Event_zwp_linux_dmabuf_feedback_v1_tranche_done
      , emitMsg compositorDestroyed $ Event_zwp_linux_dmabuf_feedback_v1_format_table staleFd (tableSize stale)
      , emitMsg compositorLive $ Event_zwp_linux_dmabuf_feedback_v1_format_table freshFd (tableSize fresh)
      , emitMsg compositorLive Event_zwp_linux_dmabuf_feedback_v1_done
      ]
  roundtrip
  received <- readIORef live.feedbackState
  liftIO $ received.formatTable @?= fresh
  where
    stale, fresh :: [(Word32, Word64)]
    stale = [(0x34325241, 0)]
    fresh = [(0x34325258, 1), (0x34325241, 2)]
    tableSize :: [(Word32, Word64)] -> Word32
    tableSize = fromIntegral . (16 *) . length

-- | The server sends @delete_id@ only for objects the client created, so a zombie of one the server created would never
-- be removed.
noZombieOfServerObject :: Assertion
noZombieOfServerObject = withSession $ \s -> do
  offer <- compositorCreatedOffer s
  sendMsg offer #destroy
  env <- getConnectionEnv
  zombies <- readTVarIO env.zombies
  liftIO . assertBool "the client keeps a zombie of the offer" . not $ Map.member (toObjectID offer.ref) zombies

-- | @delete_id@ acknowledges that the client deleted an object it created, so it may reuse the ID.
noDeleteIdForServerObject :: Assertion
noDeleteIdForServerObject = withSession $ \s -> do
  offer <- compositorCreatedOffer s
  deleted <- newIORef []
  addAnyObjectHandler $ \case
    Event_wl_display_delete_id i -> modifyIORef deleted (i :)
    _ -> pass
  sendMsg offer #destroy
  roundtrip
  readIORef deleted >>= liftIO . (@?= []) . filter (== fromAnyObjectID (toObjectID offer.ref))

-- | Have the compositor create a @wl_data_offer@ for the client, and give the client's.
compositorCreatedOffer :: Session -> Wayland Client WlDataOffer
compositorCreatedOffer s = do
  seat <- bindToInterface Wl_seat s.registry
  manager <- bindToInterface Wl_data_device_manager s.registry
  device <- newObject manager $ #get_data_device seat.ref
  roundtrip
  offer :: WlDataOffer <- liftIO . asCompositor s $ do
    compositorDevice <- getInterface device.ref.refID >>= maybe (liftIO $ assertFailure "the compositor has no wl_data_device") pure
    newObject compositorDevice Event_wl_data_device_data_offer
  roundtrip
  getInterface offer.ref.refID >>= maybe (liftIO $ assertFailure "the client has no wl_data_offer") pure

-- | The bytes of a dmabuf format table: each entry is a u32 format, 4 bytes of padding and a u64 modifier, little endian
-- on this machine.
formatTable :: [(Word32, Word64)] -> [Word8]
formatTable = concatMap $ \(format, modifier) -> bytes 4 (toInteger format) <> replicate 4 0 <> bytes 8 (toInteger modifier)
  where
    bytes n x = [fromInteger $ (x `div` (256 ^ i)) `mod` 256 | i <- [0 .. n - 1 :: Int]]

-- | Sent raw from here on, as this side's own checks refuse them before they are sent.
rejectsBufferPastPool :: Assertion
rejectsBufferPastPool = withSession $ \s -> withSharedMemory [1 .. 64] $ \fd -> do
  shm <- bindToInterface Wl_shm s.registry
  pool <- newObject shm $ #create_pool fd 64
  buffer <- newObjectID
  -- 5 rows of 16 bytes need 80 bytes.
  sendMessage (Request_wl_shm_pool_create_buffer (TObjectID $ FromClient buffer) 0 4 5 16 #argb8888) pool.ref
  liftIO $ expectErrorOn s (toObjectID pool.ref) Enum_wl_shm_error_invalid_stride

-- | 16 rows of 4 bytes fit in 64 bytes, but the last row of 4 argb8888 pixels would end at byte 76.
rejectsShortStride :: Assertion
rejectsShortStride = withSession $ \s -> withSharedMemory [1 .. 64] $ \fd -> do
  shm <- bindToInterface Wl_shm s.registry
  pool <- newObject shm $ #create_pool fd 64
  buffer <- newObjectID
  sendMessage (Request_wl_shm_pool_create_buffer (TObjectID $ FromClient buffer) 0 4 16 4 #argb8888) pool.ref
  liftIO $ expectErrorOn s (toObjectID pool.ref) Enum_wl_shm_error_invalid_stride

rejectsUnadvertisedFormat :: Assertion
rejectsUnadvertisedFormat = withSession $ \s -> withSharedMemory [1 .. 64] $ \fd -> do
  shm <- bindToInterface Wl_shm s.registry
  pool <- newObject shm $ #create_pool fd 64
  buffer <- newObjectID
  sendMessage (Request_wl_shm_pool_create_buffer (TObjectID $ FromClient buffer) 0 4 4 16 #abgr8888) pool.ref
  liftIO $ expectErrorOn s (toObjectID pool.ref) Enum_wl_shm_error_invalid_format

rejectsShrinkingPool :: Assertion
rejectsShrinkingPool = withSession $ \s -> withSharedMemory [1 .. 64] $ \fd -> do
  shm <- bindToInterface Wl_shm s.registry
  pool <- newObject shm $ #create_pool fd 64
  sendMessage (Request_wl_shm_pool_resize 32) pool.ref
  liftIO $ expectErrorOn s (toObjectID pool.ref) Enum_wl_shm_error_invalid_fd

rejectsEmptyPool :: Assertion
rejectsEmptyPool = withSession $ \s -> withSharedMemory [1 .. 64] $ \fd -> do
  shm <- bindToInterface Wl_shm s.registry
  pool <- newObjectID
  sendMessage (Request_wl_shm_create_pool (TObjectID $ FromClient pool) fd 0) shm.ref
  liftIO $ expectErrorOn s (toObjectID shm.ref) Enum_wl_shm_error_invalid_stride

-- | A pipe can't be mapped.
rejectsUnmappableFd :: Assertion
rejectsUnmappableFd = withSession $ \s -> do
  shm <- bindToInterface Wl_shm s.registry
  pool <- newObjectID
  env <- ask
  liftIO . bracket createPipe (\(r, w) -> closeFd r >> closeFd w) $ \(readEnd, _) -> usingReaderT env $ do
    sendMessage (Request_wl_shm_create_pool (TObjectID $ FromClient pool) readEnd 64) shm.ref
    liftIO $ expectErrorOn s (toObjectID shm.ref) Enum_wl_shm_error_invalid_fd

-- | Planes with a modifier other than 0 are accepted, and planes with different modifiers are refused.
dmabufModifiers :: Assertion
dmabufModifiers = withSession $ \s -> withSharedMemory [1 .. 64] $ \fd -> do
  dmabuf <- bindToInterface Zwp_linux_dmabuf_v1 s.registry
  params <- newObject dmabuf #create_params
  sendMsg params $ #add fd 0 0 16 0x0100_0000 1
  sendMsg params $ #add fd 1 0 16 0x0100_0000 1
  roundtrip
  differing <- (Nothing <$ sendMsg params (#add fd 2 0 16 0 0)) `catchW` \(e :: InvalidMessage) -> pure (Just e)
  liftIO $ assertBool "a plane with a different modifier was sent" (isJust differing)
  roundtrip
  liftIO $ tryReadMVar s.clientLoopEnded >>= \ended -> assertBool ("the connection ended: " <> show ended) (isNothing ended)

-- | Sent raw, as the compositor's own check refuses it.
rejectsMotionWithoutEnter :: Assertion
rejectsMotionWithoutEnter = withSession $ \s -> do
  seat <- bindToInterface Wl_seat s.registry
  manager <- bindToInterface Wl_data_device_manager s.registry
  device <- newObject manager $ #get_data_device seat.ref
  roundtrip
  liftIO . asCompositor s $ sendMessage (Event_wl_data_device_motion 0 (WlFixed 0) (WlFixed 0)) device.ref
  ended <- liftIO . timeout 5_000_000 $ takeMVar s.clientLoopEnded
  liftIO $ case fromException =<< ended of
    Just (_ :: ProtocolError) -> pass
    Nothing -> assertFailure $ "the connection did not end with a protocol error: " <> show ended

concurrentSelections :: Assertion
concurrentSelections = withSession $ \s -> do
  seat <- bindToInterface Wl_seat s.registry
  manager <- bindToInterface Wl_data_device_manager s.registry
  device <- newObject manager $ #get_data_device seat.ref
  env <- ask
  let setSelections = usingReaderT env . replicateM_ 2000 . sendMsg device $ #set_selection Nothing 0
  threads <- liftIO . replicateM 2 $ do
    done <- newEmptyMVar
    void $ forkFinally setSelections (putMVar done)
    pure done
  finished <- liftIO . timeout 5_000_000 $ mapM_ (takeMVar >=> either (assertFailure . displayException) pure) threads
  liftIO $ assertBool "the threads deadlocked" (isJust finished)

-- | Run with a new shared memory file holding these bytes.
withSharedMemory :: [Word8] -> (Fd -> Wayland Client a) -> Wayland Client a
withSharedMemory bytes act = do
  n :: Word32 <- liftIO randomIO
  let name = "sayland-test-" <> show n
      open = shmOpen name (ShmOpenFlags True True False True) (unionFileModes ownerReadMode ownerWriteMode)
  env <- ask
  liftIO . bracket open (const $ shmUnlink name) $ \fd -> do
    setFdSize fd (fromIntegral $ length bytes)
    handle <- fdToHandle =<< dup fd
    BS.hPut handle (BS.pack bytes) >> hClose handle
    usingReaderT env $ act fd

-- | Run the garbage collector until a condition that a finalizer makes true holds.
afterGC :: String -> IO Bool -> Assertion
afterGC failure condition = go (100 :: Int)
  where
    go 0 = assertFailure failure
    go n = do
      performMajorGC
      threadDelay 10_000
      condition >>= bool (go (n - 1)) pass

-- | A request this side checks and rejects throws `InvalidMessage`, and the connection carries on as if it was never made.
rejectsOwnRequest :: Assertion
rejectsOwnRequest = withSession $ \s -> do
  rejected <-
    (Nothing <$ withNewObjectID (sendMsg s.registry . #bind 999 . WlNewId [wl|wl_compositor|] 1))
      `catchW` \(e :: InvalidMessage) -> pure (Just e)
  liftIO $ assertBool "the bind of a global that was never advertised was sent" (isJust rejected)
  roundtrip
  liftIO $ do
    ended <- tryReadMVar s.clientLoopEnded
    assertBool ("the connection ended: " <> show ended) (isNothing ended)

-- | A request that breaks the protocol, sent without this side's checks, ends the connection with a @wl_display.error@.
reportsViolation :: Assertion
reportsViolation = withSession $ \s -> do
  ClientEnv env <- ask
  globals <- readIORef env.globals
  oid <- newObjectID
  case [name | (name, (iface, _)) <- Map.toList globals, iface == [wl|wl_compositor|]] of
    [] -> liftIO $ assertFailure "wl_compositor is not advertised"
    name : _ -> sendMessage (Request_wl_registry_bind name (WlNewId [wl|wl_compositor|] 0 oid)) s.registry.ref
  liftIO $ expectProtocolError s Err_invalid_method

-- | A message the compositor cannot decode ends the connection with a @wl_display.error@.
reportsMalformed :: Assertion
reportsMalformed = withSession $ \s -> do
  -- wl_display.sync, with the null object for its callback.
  queueRawMessage (toObjectID s.display.ref) 0 (putWlUInt 0)
  liftIO $ expectProtocolError s Err_invalid_method

-- | A request too large for the compositor to accept is refused before it is sent, and the connection carries on.
refusesLargeMessage :: Assertion
refusesLargeMessage = withSession $ \s -> do
  manager <- bindToInterface Wl_data_device_manager s.registry
  source <- newObject manager #create_data_source
  let mime = wlTextLossy . toText $ replicate maxMessageSize 'a'
  refused <- (False <$ sendMsg source (#offer mime)) `catchW` \(_ :: InvalidSize) -> pure True
  liftIO $ assertBool "the request was sent" refused
  roundtrip
  liftIO $ tryReadMVar s.clientLoopEnded >>= assertBool "the connection ended" . isNothing

-- | The ID of an object whose request was refused is given back, so the next object can have it.
refusedNewObjectFreesID :: Assertion
refusedNewObjectFreesID = withSession $ \s -> do
  compositor <- bindToInterface Wl_compositor s.registry
  shell <- bindToInterface Zwlr_layer_shell_v1 s.registry
  surface <- newObject compositor #create_surface
  let namespace = wlTextLossy . toText $ replicate maxMessageSize 'a'
  refused <- (False <$ newObject shell (#get_layer_surface surface.ref Nothing #top namespace)) `catchW` \(_ :: InvalidSize) -> pure True
  liftIO $ assertBool "the request was sent" refused
  void $ newObject compositor #create_surface
  roundtrip

-- | Like libwayland, the compositor ends the connection when a new ID skips the next one the client may use.
rejectsSkippedID :: Assertion
rejectsSkippedID = withSession $ \s -> do
  sendMessage (Request_wl_display_get_registry . TObjectID . FromClient $ mkObjectID @Client @1000) s.display.ref
  liftIO $ expectProtocolError s Err_invalid_object

-- | Once the compositor's @delete_id@ arrives, the client gives the ID to a new object. A reference to the object it
-- destroyed does not find the new one.
reusesClientID :: Assertion
reusesClientID = withSession $ \s -> do
  compositor <- bindToInterface Wl_compositor s.registry
  region <- newObject compositor #create_region
  sendMsg region #destroy
  roundtrip
  -- The roundtrip's wl_callback was freed after the region, so its ID is reused first.
  regions :: [WlRegion] <- replicateM 2 $ newObject compositor #create_region
  roundtrip
  stale <- readObjRef region.ref
  liftIO $ do
    assertBool "the ID was not reused" $ region.ref.refID `elem` map (.ref.refID) regions
    assertBool "the reference finds the new object" $ isNothing stale

-- | Once the client destroys an object the compositor created, the compositor gives its ID to a new object.
reusesCompositorID :: Assertion
reusesCompositorID = withSession $ \s -> do
  offer <- compositorCreatedOffer s
  sendMsg offer #destroy
  roundtrip
  next <- compositorCreatedOffer s
  liftIO $ next.ref.refID @?= offer.ref.refID

-- | A message to or naming a destroyed object is not sent, even once a new object has its ID.
refusesDestroyedObject :: Assertion
refusesDestroyedObject = withSession $ \s -> do
  compositor <- bindToInterface Wl_compositor s.registry
  surface <- newObject compositor #create_surface
  region <- newObject compositor #create_region
  sendMsg region #destroy
  roundtrip
  regions :: [WlRegion] <- replicateM 2 $ newObject compositor #create_region
  let refused send = (False <$ send) `catchW` \(DestroyedObject _) -> pure True
  to <- refused $ sendMsg region #destroy
  naming <- refused . sendMsg surface . #set_input_region $ Just region.ref
  roundtrip
  alive <- liftIO $ traverse (compositorObject @WlRegion s . (.ref)) regions
  liftIO $ do
    assertBool "a message to the destroyed region was sent" to
    assertBool "a message naming the destroyed region was sent" naming
    assertBool "a new region was destroyed" $ all isJust alive

-- | The client answers a ping itself. If it destroys the @xdg_wm_base@ while handling the ping, the ping counts as one
-- that reached it once destroyed: no pong is sent, no t'HandleAfter' handler runs, and the client keeps going.
ignoresEventDestroyedMeanwhile :: Assertion
ignoresEventDestroyedMeanwhile = withSession $ \s -> do
  wmBase <- bindToInterface Xdg_wm_base s.registry
  env <- getConnectionEnv
  handledAfter <- newIORef False
  modifyIORef env.eventHandlers $ \handlers ->
    [ HandleBefore $ \_ -> \case Event_xdg_wm_base_ping _ -> sendMsg wmBase #destroy
    , HandleAfter $ \_ -> \case Event_xdg_wm_base_ping _ -> writeIORef handledAfter True
    ]
      <> handlers
  roundtrip
  liftIO . asCompositor s $ getInterface wmBase.ref.refID >>= traverse_ (`sendMsg` Event_xdg_wm_base_ping 1)
  roundtrip
  ranAfter <- readIORef handledAfter
  liftIO $ do
    tryReadMVar s.clientLoopEnded >>= \ended -> assertBool ("the connection ended: " <> show ended) (isNothing ended)
    assertBool "the HandleAfter handler ran for the ignored ping" $ not ranAfter

-- | Threads creating objects at the same time still send their new IDs in the order they were allocated.
concurrentNewIDs :: Assertion
concurrentNewIDs = withSession $ \s -> do
  wl_compositor <- bindToInterface Wl_compositor s.registry
  env <- ask
  let createSurfaces = usingReaderT env . replicateM_ 100 $ newObject wl_compositor #create_surface
  threads <- liftIO . replicateM 8 $ do
    done <- newEmptyMVar
    void $ forkFinally createSurfaces (putMVar done)
    pure done
  liftIO $ mapM_ (takeMVar >=> either (assertFailure . displayException) pure) threads
  roundtrip
  liftIO $ tryReadMVar s.clientLoopEnded >>= \ended -> assertBool ("the connection ended: " <> show ended) (isNothing ended)

-- | A commit applies the surface's pending state to its current state, on both sides.
commitAppliesState :: Assertion
commitAppliesState = withSession $ \s -> do
  wl_compositor <- bindToInterface Wl_compositor s.registry
  surface <- newObject wl_compositor #create_surface
  sendMsg surface $ #set_buffer_scale 2
  scales s surface >>=@?== (1, 1)
  sendMsg surface #commit
  scales s surface >>=@?== (2, 2)

-- | Only one extension per type
surfaceExtensions :: Assertion
surfaceExtensions = withSession $ \s -> do
  wl_compositor <- bindToInterface Wl_compositor s.registry
  surface <- newObject wl_compositor #create_surface
  found <- atomically $ do
    made <- surfaceExtension surface (pure (1 :: Int))
    again <- surfaceExtension surface (pure (2 :: Int))
    other <- surfaceExtension surface (pure ("text" :: Text))
    missing <- lookupSurfaceExtension @Bool surface
    pure (made, again, other, missing)
  liftIO $ found @?= (1, 1, "text", Nothing)

-- | A synchronized subsurface's commits are sync content updates: merged into one, and applied with its parent's next commit.
syncedSubsurfaceWaits :: Assertion
syncedSubsurfaceWaits = withSession $ \s -> do
  wl_compositor <- bindToInterface Wl_compositor s.registry
  subcompositor <- bindToInterface Wl_subcompositor s.registry
  parent <- newObject wl_compositor #create_surface
  child <- newObject wl_compositor #create_surface
  void . newObject subcompositor $ #get_subsurface child.ref parent.ref
  sendMsg child $ #set_buffer_scale 2
  sendMsg child #commit
  sendMsg child $ #set_buffer_scale 3
  sendMsg child #commit
  scales s child >>=@?== (1, 1)
  liftIO $ do
    Just compositorParent <- compositorObject s parent.ref
    syncUpdates <- (.cuSyncUpdates) <$> readIORef compositorParent.pendingState
    length syncUpdates @?= 1
  sendMsg parent #commit
  scales s child >>=@?== (3, 3)

-- | A synchronized subsurface's commits are merged in the order they were committed: the later one's state replaces
-- the earlier one's, offsets add up and the damage of both is kept. Applying them one after the other instead would
-- lose the first one's damage.
syncedCommitsMergeInOrder :: Assertion
syncedCommitsMergeInOrder = withSession $ \s -> do
  (parent, child, _) <- withSubsurface s
  sendMsg child $ #set_buffer_scale 2
  sendMsg child $ #offset 1 1
  sendMsg child $ #damage 1 1 1 1
  sendMsg child #commit
  sendMsg child $ #set_buffer_scale 3
  sendMsg child $ #offset 10 10
  sendMsg child $ #damage 2 2 1 1
  sendMsg child #commit
  sendMsg parent #commit
  (client, compositor) <- states s child
  liftIO . for_ [client, compositor] $ \current -> do
    current.sBufferScale @?= 3
    current.sBufferOffset @?= (11, 11)
    sort ((.position) <$> current.sDamage) @?= [(1, 1), (2, 2)]

-- | A synchronized subsurface of a synchronized subsurface: each commit of the middle surface carries the inner one's,
-- and merging the middle one's merges the inner one's in order too. Nothing is applied before the outermost parent commits.
nestedSyncedCommitsMerge :: Assertion
nestedSyncedCommitsMerge = withSession $ \s -> do
  wl_compositor <- bindToInterface Wl_compositor s.registry
  subcompositor <- bindToInterface Wl_subcompositor s.registry
  root <- newObject wl_compositor #create_surface
  middle <- newObject wl_compositor #create_surface
  inner <- newObject wl_compositor #create_surface
  void . newObject subcompositor $ #get_subsurface middle.ref root.ref
  void . newObject subcompositor $ #get_subsurface inner.ref middle.ref
  for_ [2, 3] $ \scale -> do
    sendMsg inner $ #set_buffer_scale scale
    sendMsg inner #commit
    sendMsg middle #commit
  scales s inner >>=@?== (1, 1)
  sendMsg root #commit
  scales s inner >>=@?== (3, 3)

-- | A desynchronized subsurface's commits are desync content updates: applied right away, not with its parent's commit.
desyncedSubsurfaceApplies :: Assertion
desyncedSubsurfaceApplies = withSession $ \s -> do
  (_, child, subsurface) <- withSubsurface s
  sendMsg subsurface #set_desync
  sendMsg child $ #set_buffer_scale 2
  sendMsg child #commit
  scales s child >>=@?== (2, 2)

-- | An update whose constraint does not hold waits in the compositor's queue, and the update committed after it waits
-- behind it. Once the constraint holds, a flush applies both in order and runs their apply hooks once.
-- The update is a desync content update, so only its constraint's desync check holds it back.
-- The client applies its commits right away.
constrainedUpdateWaits :: Assertion
constrainedUpdateWaits = withSession $ \s -> do
  wl_compositor <- bindToInterface Wl_compositor s.registry
  surface <- newObject wl_compositor #create_surface
  roundtrip
  compositorSurface <- onCompositor s surface
  ready <- newTVarIO False
  applied <- newTVarIO (0 :: Int)
  let constraint = Constraint{whenDesync = const (readTVar ready), whenSync = const (pure True)}
  atomicModifyIORef' compositorSurface.pendingState $ \cu -> (cu{cuConstraints = [constraint], cuOnApply = [modifyTVar' applied (+ 1)]}, ())
  sendMsg surface $ #set_buffer_scale 2
  sendMsg surface #commit
  sendMsg surface $ #set_buffer_scale 3
  sendMsg surface #commit
  scales s surface >>=@?== (3, 1)
  readTVarIO compositorSurface.queue >>= ((@?== 2)) . length
  liftIO . asCompositor s $ do
    env <- getConnectionEnv
    atomically $ writeTVar ready True >> flushContentUpdates env compositorSurface
  scales s surface >>=@?== (3, 3)
  readTVarIO compositorSurface.queue >>= ((@?== 0)) . length
  readTVarIO applied >>=@?== 1

-- | The constraints of a synchronized subsurface's sync content update hold back its parent's update, as the two are
-- applied together. A constraint can pass for sync content updates, as FIFO's must.
syncedConstraintsHoldParent :: Assertion
syncedConstraintsHoldParent = withSession $ \s -> do
  (parent, child, _) <- withSubsurface s
  compositorParent <- onCompositor s parent
  compositorChild <- onCompositor s child
  ready <- newTVarIO False
  let constrainChild c = atomicModifyIORef' compositorChild.pendingState $ \cu -> (cu{cuConstraints = [c]}, ())
  -- Passes for a sync content update, so the parent's update is applied right away.
  constrainChild Constraint{whenDesync = const (readTVar ready), whenSync = const (pure True)}
  sendMsg child $ #set_buffer_scale 2
  sendMsg child #commit
  sendMsg parent #commit
  scales s child >>=@?== (2, 2)
  -- Checked for a sync content update, so the parent's update waits for it.
  constrainChild Constraint{whenDesync = const (readTVar ready), whenSync = const (readTVar ready)}
  sendMsg child $ #set_buffer_scale 3
  sendMsg child #commit
  sendMsg parent $ #set_buffer_scale 2
  sendMsg parent #commit
  scales s child >>=@?== (3, 2)
  scales s parent >>=@?== (2, 1)
  liftIO . asCompositor s $ do
    env <- getConnectionEnv
    atomically $ writeTVar ready True >> flushContentUpdates env compositorParent
  scales s child >>=@?== (3, 3)
  scales s parent >>=@?== (2, 2)

-- | Each update waits for the barrier, then sets it.
-- The barrier starts down, so the first is applied right away, and the compositor applies one more per clear.
fifoBarrierHolds :: Assertion
fifoBarrierHolds = withSession $ \s -> do
  wl_compositor <- bindToInterface Wl_compositor s.registry
  surface <- newObject wl_compositor #create_surface
  fifo <- withFifo s surface
  compositorSurface <- onCompositor s surface
  let clearBarrier =
        liftIO . asCompositor s $ getConnectionEnv >>= \env -> atomically (clearFifoBarrier env compositorSurface)

  -- each update does what a fifo client usually does: wait for the previous frame's barrier, then raise its own
  for_ [2, 3, 4] $ \scale -> do
    sendMsg fifo #wait_barrier -- adds a constraint to the pending cuConstraints that waits while the barrier is up
    sendMsg fifo #set_barrier -- adds `writeTVar barrier True` to the pending cuOnApply
    sendMsg surface $ #set_buffer_scale scale
    sendMsg surface #commit -- the surface isn't a subsurface, so its update is queued and flushed on the compositor

  -- 2: the barrier was never raised, so its constraint passes. it is applied, and its cuOnApply raises the barrier.
  -- 3: the barrier is up, so it waits in the queue.
  -- 4: waits behind 3.

  -- the client applies every commit right away, so only the compositor's scale shows the barrier at work.
  scales s surface >>=@?== (4, 2)
  clearBarrier -- 3's constraint passes and it is applied. in the same transaction its cuOnApply raises the barrier again, so 4 keeps waiting
  scales s surface >>=@?== (4, 3)
  clearBarrier -- 4 is applied and raises the barrier, with nothing left to wait for it
  scales s surface >>=@?== (4, 4)

-- | The child raises its barrier, then waits for it. The wait is ignored, as the child is synchronized.
syncedSubsurfaceIgnoresFifo :: Assertion
syncedSubsurfaceIgnoresFifo = withSession $ \s -> do
  (parent, child, _) <- withSubsurface s
  fifo <- withFifo s child
  sendMsg fifo #set_barrier -- adds `writeTVar barrier True` to the child's pending cuOnApply
  sendMsg child #commit -- the child is synchronized, so its update is cached in the parent's pending cuSyncUpdates, not applied
  sendMsg parent #commit -- the parent's update is applied, and the child's with it. the child's cuOnApply runs and the barrier goes up.
  roundtrip -- wait until the compositor has handled both commits
  barrier <- onCompositor s child >>= atomically . (readTVar <=< fifoBarrier) -- read the child's barrier on the compositor
  liftIO $ assertBool "the child's barrier is down but it should be up" barrier
  sendMsg fifo #wait_barrier -- adds a constraint to the child's pending cuConstraints that waits while the barrier is up
  sendMsg child $ #set_buffer_scale 3 -- Request a state update, compositor's scale only becomes 3 once this update is applied
  sendMsg child #commit -- cached in the parent's pending cuSyncUpdates again, so its constraint is checked with whenSync
  sendMsg parent #commit -- whenSync passes even though the barrier is up, so nothing holds the parent's update back and both are applied
  scales s child >>=@?== (3, 3) -- the client applies right away; the compositor only has 3 if the barrier was ignored

-- | A @get_fifo@ sent without for a surface that already has a fifo object ends the connection.
rejectsSecondFifo :: Assertion
rejectsSecondFifo = withSession $ \s -> do
  wl_compositor <- bindToInterface Wl_compositor s.registry
  surface <- newObject wl_compositor #create_surface
  manager <- bindToInterface Wp_fifo_manager_v1 s.registry
  _ <- newObject manager $ #get_fifo surface.ref
  oid <- newObjectID
  sendMessage (Request_wp_fifo_manager_v1_get_fifo (TObjectID $ FromClient oid) surface.ref) manager.ref
  liftIO $ do
    ended <- takeMVar s.clientLoopEnded
    case fromException ended of
      Just (e :: ProtocolError) -> do
        e.object @?= Just (toObjectID manager.ref)
        e.code @?= errorCode Enum_wp_fifo_manager_v1_error_already_exists
      Nothing -> assertFailure $ "the connection ended with something else: " <> displayException ended

-- | A fifo object for a surface, made on the compositor too.
withFifo :: Session -> WlSurface -> Wayland Client WpFifoV1
withFifo s surface = do
  manager <- bindToInterface Wp_fifo_manager_v1 s.registry
  fifo <- newObject manager $ #get_fifo surface.ref
  roundtrip
  pure fifo

-- | A surface with a subsurface, synchronized as subsurfaces start out, made on the compositor too.
withSubsurface :: Session -> Wayland Client (WlSurface, WlSurface, WlSubsurface)
withSubsurface s = do
  wl_compositor <- bindToInterface Wl_compositor s.registry
  subcompositor <- bindToInterface Wl_subcompositor s.registry
  parent <- newObject wl_compositor #create_surface
  child <- newObject wl_compositor #create_surface
  subsurface <- newObject subcompositor $ #get_subsurface child.ref parent.ref
  roundtrip
  pure (parent, child, subsurface)

-- | The compositor's object for a surface the client made.
onCompositor :: Session -> WlSurface -> Wayland Client WlSurface
onCompositor s surface = liftIO $ compositorObject s surface.ref >>= maybe (assertFailure "the compositor has no wl_surface") pure

-- | A surface's current state on the client and on the compositor, after a roundtrip.
states :: Session -> WlSurface -> Wayland Client (SurfaceState, SurfaceState)
states s surface = do
  roundtrip
  client <- readTVarIO surface.state
  compositor <- onCompositor s surface >>= readTVarIO . (.state)
  pure (client, compositor)

-- | The buffer scale of a surface's current state on the client and on the compositor, after a roundtrip.
scales :: Session -> WlSurface -> Wayland Client (Int, Int)
scales s surface = do
  roundtrip
  client <- (.sBufferScale) <$> readTVarIO surface.state
  compositor <-
    liftIO $ compositorObject s surface.ref >>= \case
      Nothing -> assertFailure "the compositor has no wl_surface"
      Just compositorSurface -> (.sBufferScale) <$> readTVarIO compositorSurface.state
  pure (client, compositor)

-- | Layer surface requests are double-buffered: they apply to both sides with the next commit of the surface.
layerStateAppliesOnCommit :: Assertion
layerStateAppliesOnCommit = withSession $ \s -> do
  compositor <- bindToInterface Wl_compositor s.registry
  shell <- bindToInterface Zwlr_layer_shell_v1 s.registry
  surface <- newObject compositor #create_surface
  layerSurface <- newObject shell $ #get_layer_surface surface.ref Nothing #top [wl|test|]
  let anchor = Enum_zwlr_layer_surface_v1_anchor{anchor_top = True, anchor_bottom = False, anchor_left = True, anchor_right = False}
  sendMsg layerSurface $ #set_size 100 50
  sendMsg layerSurface $ #set_anchor anchor
  sendMsg layerSurface $ #set_exclusive_zone 10
  sendMsg layerSurface $ #set_margin 1 2 3 4
  sendMsg layerSurface $ #set_keyboard_interactivity #exclusive
  sendMsg layerSurface $ #set_layer #overlay
  layerStates s layerSurface >>=@?== (initialLayerState #top, initialLayerState #top)
  sendMsg surface #commit
  let committed =
        LayerState
          { layer = #overlay
          , requestedSize = (100, 50)
          , anchor
          , exclusiveZone = 10
          , margin = Margin{top = 1, right = 2, bottom = 3, left = 4}
          , keyboardInteractivity = #exclusive
          }
  layerStates s layerSurface >>=@?== (committed, committed)

-- | The state of a layer surface on the client and on the compositor, after a roundtrip.
layerStates :: Session -> ZwlrLayerSurfaceV1 -> Wayland Client (LayerState, LayerState)
layerStates s layerSurface = do
  roundtrip
  client <- readTVarIO layerSurface.layerState
  compositor <-
    liftIO $ compositorObject s layerSurface.ref >>= \case
      Nothing -> assertFailure "the compositor has no zwlr_layer_surface_v1"
      Just compositorLayerSurface -> readTVarIO compositorLayerSurface.layerState
  pure (client, compositor)

-- | An ack drops the configure it names and the ones before it.
layerConfigureAck :: Assertion
layerConfigureAck = withSession $ \s -> do
  compositor <- bindToInterface Wl_compositor s.registry
  shell <- bindToInterface Zwlr_layer_shell_v1 s.registry
  surface <- newObject compositor #create_surface
  layerSurface <- newObject shell $ #get_layer_surface surface.ref Nothing #top [wl|test|]
  roundtrip
  compositorLayerSurface <- liftIO $ compositorObject s layerSurface.ref >>= maybe (assertFailure "the compositor has no zwlr_layer_surface_v1") pure
  liftIO . asCompositor s $ do
    sendMsg compositorLayerSurface $ Event_zwlr_layer_surface_v1_configure 1 100 50
    sendMsg compositorLayerSurface $ Event_zwlr_layer_surface_v1_configure 2 200 100
  roundtrip
  atomically (tryReadTMVar layerSurface.pending) >>=@?== Just (LayerUnacked $ LayerConfigure 1 100 50 :| [LayerConfigure 2 200 100])
  refused <- (False <$ sendMsg layerSurface (#ack_configure 3)) `catchW` \(_ :: InvalidMessage) -> pure True
  liftIO $ assertBool "the ack of a configure the client never got was sent" refused
  sendMsg layerSurface $ #ack_configure 2
  roundtrip
  for_ [layerSurface, compositorLayerSurface] $ \side -> do
    atomically (tryReadTMVar side.pending) >>=@?== Nothing
    readTVarIO side.acked >>=@?== Just (LayerConfigure 2 200 100)

-- | LayerClosed replaces the configures not acked yet.
layerClosed :: Assertion
layerClosed = withSession $ \s -> do
  compositor <- bindToInterface Wl_compositor s.registry
  shell <- bindToInterface Zwlr_layer_shell_v1 s.registry
  surface <- newObject compositor #create_surface
  layerSurface <- newObject shell $ #get_layer_surface surface.ref Nothing #top [wl|test|]
  roundtrip
  compositorLayerSurface <- liftIO $ compositorObject s layerSurface.ref >>= maybe (assertFailure "the compositor has no zwlr_layer_surface_v1") pure
  liftIO . asCompositor s $ do
    sendMsg compositorLayerSurface $ Event_zwlr_layer_surface_v1_configure 1 100 50
    sendMsg compositorLayerSurface Event_zwlr_layer_surface_v1_closed
  roundtrip
  atomically (tryReadTMVar layerSurface.pending) >>=@?== Just LayerClosed

-- | A handler added with a label runs after the object handled the event, and not for a later object given its ID.
objectEventHandler :: Assertion
objectEventHandler = withSession $ \s -> do
  compositor <- bindToInterface Wl_compositor s.registry
  shell <- bindToInterface Zwlr_layer_shell_v1 s.registry
  firstSurface <- newObject compositor #create_surface
  surfaces :: [WlSurface] <- replicateM 2 $ newObject compositor #create_surface
  let newLayerSurface surface = newObject shell $ #get_layer_surface surface.ref Nothing #top [wl|test|]
      configure layerSurface = do
        roundtrip
        compositorLayerSurface <- liftIO $ compositorObject s layerSurface.ref >>= maybe (assertFailure "the compositor has no zwlr_layer_surface_v1") pure
        liftIO . asCompositor s . sendMsg compositorLayerSurface $ Event_zwlr_layer_surface_v1_configure 1 100 50
        roundtrip
  layerSurface <- newLayerSurface firstSurface
  handled <- newIORef []
  addObjectHandler layerSurface #configure $ \serial width height -> do
    pending <- atomically $ tryReadTMVar layerSurface.pending
    modifyIORef handled (<> [(LayerConfigure{serial, width, height}, pending)])
  configure layerSurface
  readIORef handled >>=@?== [(LayerConfigure 1 100 50, Just . LayerUnacked $ pure (LayerConfigure 1 100 50))]
  sendMsg layerSurface #destroy
  roundtrip
  later <- traverse newLayerSurface surfaces
  liftIO . assertBool "the ID was not reused" $ layerSurface.ref.refID `elem` map (.ref.refID) later
  traverse_ configure later
  length <$> readIORef handled >>=@?== 1

-- | A compositor's handler for a request gets it from every object, with the object's ID.
anyObjectHandlerWithID :: Assertion
anyObjectHandlerWithID = withSession $ \s -> do
  committed <- newIORef []
  liftIO . asCompositor s . addAnyObjectHandlerWithID $ \oid -> \case
    Request_wl_surface_commit -> modifyIORef committed (<> [oid])
    _ -> pass
  compositor <- bindToInterface Wl_compositor s.registry
  surfaces :: [WlSurface] <- replicateM 2 $ newObject compositor #create_surface
  for_ surfaces (`sendMsg` #commit)
  roundtrip
  readIORef committed >>=@?== map (toObjectID . (.ref)) surfaces

-- | A second layer surface for a surface is a role error.
rejectsSecondLayerSurface :: Assertion
rejectsSecondLayerSurface = withSession $ \s -> do
  compositor <- bindToInterface Wl_compositor s.registry
  shell <- bindToInterface Zwlr_layer_shell_v1 s.registry
  surface <- newObject compositor #create_surface
  void . newObject shell $ #get_layer_surface surface.ref Nothing #top [wl|first|]
  withNewObjectID $ \i ->
    sendMessage (Request_zwlr_layer_shell_v1_get_layer_surface (TObjectID $ toAnyObjectID i) surface.ref Nothing #top [wl|second|]) shell.ref
  liftIO $ expectErrorOn s (toObjectID shell.ref) Enum_zwlr_layer_shell_v1_error_role

-- | The client's result comes back, after the event loop delivered the replies the client waited for.
eventLoopReturns :: Assertion
eventLoopReturns = withCompositor $ \path _ -> do
  result <- bracket (waylandConnect table path) waylandClose . runReaderT . withEventLoop $ do
    roundtrip
    pure (42 :: Int)
  result @?= 42

-- | The protocol error that ends the event loop interrupts the client, which would otherwise wait forever.
eventLoopThrows :: Assertion
eventLoopThrows = withCompositor $ \path _ -> do
  result <- try . bracket (waylandConnect table path) waylandClose . runReaderT . withEventLoop $ do
    display <- getWlDisplay
    registry <- newObject display #get_registry
    -- A second registry with the same ID breaks the protocol.
    sendMessage (Request_wl_display_get_registry registry.ref.refID) display.ref
    untilDisconnected
  case result of
    Left (e :: ProtocolError) -> e.code @?= errorCode Err_invalid_object
    Right () -> assertFailure "the client finished without the event loop's error"

-- | When the compositor ends the connection, `untilDisconnected` returns instead of throwing.
untilDisconnectedReturns :: Assertion
untilDisconnectedReturns = withCompositor $ \path compositor ->
  bracket (waylandConnect table path) waylandClose . runReaderT . withEventLoop $ do
    roundtrip
    -- Hang up after the client is waiting. A hangup before would be thrown at the client like any other.
    let hangUp = threadDelay 100_000 >> readTVarIO compositor.clients >>= mapM_ (\client -> shutdown client.connectionSocket ShutdownBoth)
    void . liftIO $ forkIO hangUp
    untilDisconnected

-- Harness {{{

-- | A client connected to a compositor of its own, with the registry's globals already received.
data Session = Session
  { compositor :: ServerEnv
  , display :: WlDisplay
  , registry :: WlRegistry
  , clientLoopEnded :: MVar SomeException
  -- ^ Filled when the client's event loop ends, which it only does with an exception.
  }

-- | An object the compositor creates gets an ID from the server's range and does not replace one of the client's.
serverIDsDoNotCollide :: Assertion
serverIDsDoNotCollide = withSession $ \s -> do
  seat <- bindToInterface Wl_seat s.registry
  manager <- bindToInterface Wl_data_device_manager s.registry
  device <- newObject manager $ #get_data_device seat.ref
  roundtrip
  offer <- liftIO . asCompositor s $ do
    compositorDevice <- getInterface device.ref.refID >>= maybe (error "the compositor has no wl_data_device") pure
    newObject compositorDevice Event_wl_data_device_data_offer
  roundtrip
  liftIO $ assertBool "the offer's ID is not in the server's range" (fromAnyObjectID (toObjectID offer.ref) >= 0xff000000)
  getInterface s.registry.ref.refID >>= liftIO . assertBool "the client's registry was replaced" . isJust
  void $ bindToInterface Wl_compositor s.registry -- the registry still works
  roundtrip

-- | Like libwayland, the compositor ends the connection when a request is sent to an object it doesn't have.
rejectsUnknownObject :: Assertion
rejectsUnknownObject = withSession $ \s -> do
  shm <- bindToInterface Wl_shm s.registry
  sendMsg shm #release
  roundtrip
  -- wl_shm.create_pool on the released wl_shm.
  queueRawMessage (toObjectID shm.ref) 0 (putWlUInt 0 >> putWlInt 0)
  liftIO $ expectProtocolError s Err_invalid_object

-- | A new object with the ID of an object that still exists ends the connection, instead of replacing that object.
rejectsReusedID :: Assertion
rejectsReusedID = withSession $ \s -> do
  sendMessage (Request_wl_display_get_registry s.registry.ref.refID) s.display.ref
  liftIO $ expectProtocolError s Err_invalid_object

-- | Run a client against a compositor. Both from this library.
withSession :: (Session -> Wayland Client ()) -> Assertion
withSession test = withCompositor $ \path compositor -> do
  ClientEnv client <- waylandConnect table path
  clientLoopEnded <- newEmptyMVar
  bracket (forkClientLoop client clientLoopEnded) (\t -> killThread t >> closeConnection client) $ \_ ->
    usingReaderT (ClientEnv client) $ do
      display <- getWlDisplay
      registry <- newObject display #get_registry
      let session = Session{compositor, display, registry, clientLoopEnded}
      roundtrip
      test session
  where
    forkClientLoop :: ConnectionEnv Client -> MVar SomeException -> IO ThreadId
    forkClientLoop client ended = forkFinally (usingReaderT (ClientEnv client) $ clientLoop client.connectionSocket) (either (void . tryPutMVar ended) pure)

-- | Run a compositor from this library on a socket of its own, and something given the socket's path.
-- Waits for the compositor to drop its clients after, so they must disconnect.
-- A test that does not finish in time fails which catches hangs.
withCompositor :: (FilePath -> ServerEnv -> IO ()) -> Assertion
withCompositor act = do
  tmp <- getTemporaryDirectory
  n :: Word32 <- randomIO
  let dir = tmp <> "/sayland-test-" <> show n
      path = dir <> "/wayland-0"
  finished <- timeout 10_000_000
    . bracket_ (createDirectory dir) (removeDirectoryRecursive dir)
    $ bracket (quiet <$> waylandListen table path) waylandServerClose
    $ \compositor -> do
      -- The client disconnecting ends the compositor's connection to it, which the compositor then drops.
      let compositorDropsClients = atomically $ readTVar compositor.clients >>= check . Map.null
      bracket (forkIO $ listenForClients compositor) (\t -> compositorDropsClients >> killThread t) . const $ act path compositor
  maybe (assertFailure "timed out") pure finished

-- | Silence the compositor's logger, unless @WAYLAND_DEBUG@ asks for the server. Some tests break the protocol on purpose,
-- and the errors the compositor logs for that would garble the test report.
quiet :: ServerEnv -> ServerEnv
quiet env = if env.serverLogger.minLevel == LogDebug then env else env{serverLogger = silentLogger}

-- | Run something as the compositor, on its connection to its only client.
asCompositor :: Session -> Wayland Server a -> IO a
asCompositor s act =
  readTVarIO s.compositor.clients >>= \clients -> case Map.toList clients of
    [(serial, client)] -> usingReaderT (ClientServerEnv s.compositor client serial) act
    _ -> assertFailure $ "the compositor has " <> show (Map.size clients) <> " clients, not 1"

-- | Get an object from the compositor from its only client.
compositorObject :: (Object o) => Session -> ObjRef (IfaceOf o) -> IO (Maybe o)
compositorObject s = asCompositor s . getInterface . (.refID)

-- | The client's connection ends with a @wl_display.error@ about the display, with this code.
expectProtocolError :: Session -> Enum_wl_display_error -> Assertion
expectProtocolError s = expectErrorOn s (toObjectID s.display.ref)

-- | The client's connection ends with a @wl_display.error@ about this object, with this code.
expectErrorOn :: (ErrorCode e) => Session -> AnyObjectID -> e -> Assertion
expectErrorOn s object code = do
  ended <- takeMVar s.clientLoopEnded
  case fromException ended of
    Just (e :: ProtocolError) -> do
      e.object @?= Just object
      e.code @?= errorCode code
    Nothing -> assertFailure $ "the connection ended with something else: " <> displayException ended

-- }}}

-- vim: foldmethod=marker
