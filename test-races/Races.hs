{-# LANGUAGE QuasiQuotes #-}

-- | Description : Races, looked for by dejafu.
--
-- Each test is a setup, run once with each thread running until it blocks, then a race whose interleavings dejafu
-- explores. A test fails if any interleaving throws or deadlocks. Each test's comment says why the library wins the
-- race, or how it loses it.
module Main (main) where

import Control.Monad (replicateM, unless, void, when, (>=>))
import Control.Monad.Reader (runReaderT)
import Data.ByteString qualified as BS
import Data.Foldable (for_, toList, traverse_)
import Data.List (isInfixOf)
import Data.Map qualified as Map
import Data.Maybe (listToMaybe)
import Harness
import RaceTest
import Sayland
import Sayland.Internal.Core (getConnectionEnv)
import Sayland.Internal.Prelude
import Sayland.Internal.Seam (ErrorCall (..), IOException, SomeException, catch, connectTo, displayException, fdInode, liftConc, memfd, recv, throwM, try)
import Sayland.Internal.Seam qualified as Kernel (close)
import Test.DejaFu (inspectTVar, registerInvariant)
import Test.Tasty
import Prelude qualified as Base (IO)

main :: Base.IO ()
main =
  defaultMain
    $ testGroup
      "Races"
      -- Tasty starts the tests in this order, so the slowest come first, not to start last.
      [ testGroup
          "Data devices"
          [ raceTest "a handed-over data source is destroyed once, by sayland, when cancelled" cancelledSource
          , raceTest "two client threads setting the selection at once do not hang" setSelectionAtOnce
          , raceTest "a second drag started at once fails instead of hanging" startDragAtOnce
          ]
      , testGroup
          "Connections"
          [ raceTest "clients connecting at once get their own connections, which are dropped when they leave" clientsConnectAtOnce
          , -- Too many interleavings to explore systematically, so it tries random ones, the same on each run.
            raceTestWith (randomInterleavings 1000 defaultExploration{socketBuffer = Just 12}) "full socket buffers in both directions do not deadlock the connection" fullBuffers
          , knownRace "a client that finished keeps its result when the compositor hangs up at the same time" finishedClient
          , knownRace "closing the compositor closes the connection of a client it is accepting" serverCloseClosesAccepted
          , raceTest "sending to a client that disconnects fails with Disconnected" sendToDisconnected
          ]
      , testGroup
          "Surfaces"
          [ raceTest "fifo updates are applied in order while the compositor clears the barrier" fifoInOrder
          , raceTest "a destroyed subsurface does not come back when the compositor applies a queued update" destroyedSubsurface
          , raceTest "two compositor threads completing a surface's frame callbacks send each done once" frameCallbacks
          ]
      , testGroup
          "Requests and objects"
          [ raceTest "fds sent by client threads at once arrive with their requests" fdsWithRequests
          , raceTest "compositor threads creating objects at once send their new IDs in order" compositorIDs
          , raceTest "client threads creating objects at once send their new IDs in order" clientIDs
          , knownRace "no event handler runs for an object once its destroy request returned" noHandlerAfterDestroy
          , raceTest "an event to an object the client destroyed does not leave its fd for the next event" noStaleFds
          , raceTest "threads adding handlers at once keep all of them" handlersKept
          , raceTest "the debug log shows requests in the order they were sent" logInWireOrder
          , raceTest "roundtrip returns once the compositor replied" $ (`asClient` roundtrip) <$> session
          ]
      , raceTest "a workspace is in a group exactly when the group has the workspace" workspaces
      , knownRace "a client reading an output sees the properties of one wl_output.done" outputDone
      ]

-- Requests and objects {{{

-- | `withNewObjectID` holds the ID counter while it sends, so the compositor never sees an ID skip ahead.
clientIDs :: Race
clientIDs = do
  s <- session
  wl_compositor <- asClient s $ bindToInterface Wl_compositor s.registry
  pure $ twice (asClient s $ newObject wl_compositor #create_surface) >> settle s

-- | Like `clientIDs`, for objects the compositor makes, whose IDs the client checks.
compositorIDs :: Race
compositorIDs = do
  s <- session
  (device, _, _, _) <- dataDevice s
  compositorDevice :: WlDataDevice <- compositorSide s device.ref
  pure $ twice (asCompositor s $ newObject compositorDevice Event_wl_data_device_data_offer) >> settle s

-- | Each request is queued with its fds, and the writer thread sends the two together, so the compositor matches them
-- up whatever order the requests go in.
fdsWithRequests :: Race
fdsWithRequests = do
  s <- session
  shm <- asClient s $ bindToInterface Wl_shm s.registry
  small <- memfd 16
  big <- memfd 32
  pure $ do
    let pool fd size = asClient s . newObject shm $ #create_pool fd size
    (smallPool, bigPool) <- concurrently (pool small 16) ("thread-2", pool big 32)
    settle s
    for_ [(smallPool, small), (bigPool, big)] $ \(clientPool, fd) -> do
      compositorPool :: WlShmPool <- compositorSide s clientPool.ref
      sameFile compositorPool.fd fd

-- | The client drops an object when it sends its destroy request, and ignores the events still on their way to it. An
-- ignored event's fds must not stay in the queue for the next event that carries an fd.
--
-- The compositor sends a keymap to each of two keyboards while the client releases the first.
noStaleFds :: Race
noStaleFds = do
  s <- session
  keymaps <- newTVarIO mempty
  asClient s . addAnyObjectHandlerWithID $ \oid -> \case
    Event_wl_keyboard_keymap _ fd _ -> atomically . modifyTVar' keymaps $ Map.insert oid fd
    _ -> pass
  (keyboard1, keyboard2) <- asClient s $ do
    seat <- bindToInterface Wl_seat s.registry
    (,) <$> newObject seat #get_keyboard <*> newObject seat #get_keyboard
  settle s
  compositorKeyboard1 :: WlKeyboard <- compositorSide s keyboard1.ref
  compositorKeyboard2 :: WlKeyboard <- compositorSide s keyboard2.ref
  fd1 <- memfd 1
  fd2 <- memfd 1
  pure $ do
    let keymap keyboard fd = asCompositor s . sendMsg keyboard $ Event_wl_keyboard_keymap #xkb_v1 fd 1
    _ <- concurrently (asClient s $ sendMsg keyboard1 #release) ("compositor", unlessDestroyed (keymap compositorKeyboard1 fd1) >> keymap compositorKeyboard2 fd2)
    received <- atomically $ readTVar keymaps >>= maybe retry pure . Map.lookup (toObjectID keyboard2.ref)
    sameFile received fd2

-- | The event loop looks an object up, then runs its handlers. A destroy request in between does not stop them, so a
-- handler can run for an object whose destroy request already returned. libwayland dispatches events in the thread that
-- reads them, so with one thread this cannot happen.
noHandlerAfterDestroy :: Race
noHandlerAfterDestroy = do
  s <- session
  destroyed <- newIORef False
  lateEvents <- newIORef (0 :: Int)
  (surface, output) <- asClient s $ do
    wl_compositor <- bindToInterface Wl_compositor s.registry
    (,) <$> newObject wl_compositor #create_surface <*> bindToInterface Wl_output s.registry
  asClient s . addAnyObjectHandlerWithID $ \oid (_ :: Event_wl_surface) ->
    when (oid == toObjectID surface.ref) $ readIORef destroyed >>= \yes -> when yes $ atomicModifyIORef' lateEvents (\n -> (n + 1, ()))
  settle s
  compositorSurface :: WlSurface <- compositorSide s surface.ref
  pure $ do
    let destroy = asClient s (sendMsg surface #destroy) >> atomicWriteIORef destroyed True
    _ <- concurrently destroy ("compositor", unlessDestroyed . asCompositor s . sendMsg compositorSurface $ Event_wl_surface_enter output.ref)
    settle s
    readIORef lateEvents >>= (@?= 0)

handlersKept :: Race
handlersKept = do
  s <- session
  let ClientEnv conn = s.client
      count = length <$> readIORef conn.eventHandlers
  before <- count
  pure $ do
    twice . asClient s $ addAnyObjectHandler (\(_ :: Event_wl_display) -> pass)
    count >>= (@?= before + 2)

-- | The writer thread, the only thread that sends, logs each message as it sends it. So two threads sending at once
-- log their messages in the order they go over the wire.
logInWireOrder :: Race
logInWireOrder = do
  logged <- newTVarIO []
  compositor <- listening id
  s <- flip connecting compositor $ \logger ->
    logger{minLevel = LogDebug, writeMessage = \_ _ text -> atomically $ modifyTVar' logged (text :)}
  received <- newTVarIO []
  asCompositor s . addAnyObjectHandlerWithID $ \oid -> \case
    Request_wl_surface_set_buffer_scale _ -> atomically $ modifyTVar' received (oid :)
    _ -> pass
  (surface1, surface2) <- asClient s $ do
    wl_compositor <- bindToInterface Wl_compositor s.registry
    (,) <$> newObject wl_compositor #create_surface <*> newObject wl_compositor #create_surface
  settle s
  pure $ do
    let scale surface = asClient s . sendMsg surface $ #set_buffer_scale 2
    _ <- concurrently (scale surface1) ("thread-2", scale surface2)
    settle s
    inLog <- reverse . filter ("set_buffer_scale" `isInfixOf`) <$> readTVarIO logged
    onWire <- reverse <$> readTVarIO received
    -- A logged message reads like @wl_surface#5.set_buffer_scale { scale: 2 }@.
    let objectIn = takeWhile (/= '.') . drop 1 . dropWhile (/= '#')
    (objectIn <$> inLog) @?= (show . fromAnyObjectID <$> onWire)

-- }}}

-- Connections {{{

-- | `withEventLoop` hands the exception that ends the event loop to the client with 'throwTo'. When the compositor
-- hangs up as the client finishes, the exception can arrive after the client's last action, and the client's result
-- is lost: `withEventLoop` throws `Disconnected` though the client did all it had to.
finishedClient :: Race
finishedClient = do
  compositor <- listening id
  client <- waylandSetup table
  compositorSocket <- atomically $ readTVar compositor.clients >>= maybe retry (pure . (.connectionSocket)) . listToMaybe . Map.elems
  finished <- newIORef False
  pure $ do
    let run = do
          result <- try . runReaderT (withEventLoop $ atomicWriteIORef finished True) $ client
          done <- readIORef finished
          case result of
            Left (e :: SomeException) | done -> failTest $ "the client did all it had to, then withEventLoop threw: " <> displayException e
            _ -> pass
    void $ concurrently run ("compositor", Kernel.close compositorSocket)

-- | `waylandServerClose` closes the connections in the client map, but misses a client the accept loop accepted and did
-- not add yet: its connection stays open, and the client never hears the compositor went away.
serverCloseClosesAccepted :: Race
serverCloseClosesAccepted = do
  compositor <- listening id
  let untilClosed sock = recv sock >>= \(bytes, _) -> unless (BS.null bytes) (untilClosed sock)
      client =
        try (connectTo compositor.socketPath) >>= \case
          Left (_ :: IOException) -> pass -- The compositor closed first.
          Right sock -> untilClosed sock
  pure . void $ concurrently (waylandServerClose compositor) ("client", client)

-- | When a client disconnects, the compositor's thread for it closes the socket. A compositor thread sending to the
-- client meanwhile must get `Disconnected`, which is what a compositor handling disconnects catches.
sendToDisconnected :: Race
sendToDisconnected = do
  s <- session
  compositorRegistry :: WlRegistry <- compositorSide s s.registry.ref
  let ClientEnv conn = s.client
      send =
        asCompositor s (sendMsg compositorRegistry $ Event_wl_registry_global_remove 7) `catch` \case
          Disconnected -> pass
          e -> throwIO e
  pure . void $ concurrently (Kernel.close conn.connectionSocket) ("compositor", send >> send)

-- | The event loop sends some requests itself, like @xdg_wm_base.pong@. If it wrote the pong itself, it could wait for
-- room in the socket while the compositor waits for it to read the events it is blocked sending. The loop only queues
-- the pong, and the writer thread alone waits on the socket, so the loop keeps reading.
--
-- The buffers hold one message, so a few messages fill them.
fullBuffers :: Race
fullBuffers = do
  s <- session
  pongs <- newTVarIO (0 :: Int)
  asCompositor s . addAnyObjectHandler $ \case
    Request_xdg_wm_base_pong _ -> atomically $ modifyTVar' pongs (+ 1)
    _ -> pass
  wmBase <- asClient s $ bindToInterface Xdg_wm_base s.registry
  settle s
  compositorWmBase :: XdgWmBase <- compositorSide s wmBase.ref
  pure $ do
    (callbacks, _) <- concurrently (asClient s . replicateM 3 $ newObject s.display #sync) ("compositor", asCompositor s . sendMsg compositorWmBase $ Event_xdg_wm_base_ping 1)
    atomically $ readTVar pongs >>= check . (>= 1)
    for_ callbacks $ \callback -> atomically $ readTVar callback.done >>= check

-- | The client serial is taken in a transaction, so each client gets its own entry in the client map.
clientsConnectAtOnce :: Race
clientsConnectAtOnce = do
  compositor <- listening id
  seen <- newTVarIO (0 :: Int)
  let client = do
        env <- waylandSetup table
        -- Both clients are in the map at once, so they got different serials. Neither leaves before both saw that.
        atomically $ readTVar compositor.clients >>= check . (== 2) . Map.size
        atomically $ modifyTVar' seen (+ 1)
        atomically $ readTVar seen >>= check . (== 2)
        waylandClose env
  pure $ twice client >> atomically (readTVar compositor.clients >>= check . Map.null)

-- }}}

-- Surfaces {{{

-- | Two compositor threads can complete a surface's frame callbacks at once, say the frame clocks of two outputs it is
-- on. They take the callbacks in one transaction, so each callback gets one @done@.
frameCallbacks :: Race
frameCallbacks = do
  s <- session
  surface <- asClient s $ do
    wl_compositor <- bindToInterface Wl_compositor s.registry
    surface <- newObject wl_compositor #create_surface
    void $ newObject surface #frame
    surface <$ sendMsg surface #commit
  settle s
  compositorSurface :: WlSurface <- compositorSide s surface.ref
  pure $ do
    sent <- newTVarIO (0 :: Int)
    twice . asCompositor s $ do
      callbacks <- atomically $ takeFrameCallbacks compositorSurface
      for_ callbacks $ getInterface . (.refID) >=> traverse_ (\(callback :: WlCallback) -> sendMsg callback (Event_wl_callback_done 0) >> atomically (modifyTVar' sent (+ 1)))
    readTVarIO sent >>= (@?= 1)

-- | Commits and barrier clears both flush the surface's queue in a transaction, so each update is applied once, in the
-- order the client committed them.
fifoInOrder :: Race
fifoInOrder = do
  s <- session
  (surface, fifo) <- asClient s $ do
    wl_compositor <- bindToInterface Wl_compositor s.registry
    surface <- newObject wl_compositor #create_surface
    manager <- bindToInterface Wp_fifo_manager_v1 s.registry
    (surface,) <$> newObject manager (#get_fifo surface.ref)
  settle s
  compositorSurface :: WlSurface <- compositorSide s surface.ref
  -- Applied updates only ever raise the scale: the queue never applies one out of order.
  liftConc . registerInvariant $ do
    current <- inspectTVar compositorSurface.state
    queued <- inspectTVar compositorSurface.queue
    let scales = [scale | DesyncContentUpdate cu <- toList queued, Just scale <- [cu.cuBufferScale]]
    when (any ((<= current.sBufferScale) . fromIntegral) scales) . throwM $ ErrorCall "an update was applied before one committed earlier"
  let commits = asClient s . for_ [2, 3] $ \scale -> do
        sendMsg fifo #wait_barrier
        sendMsg fifo #set_barrier
        sendMsg surface $ #set_buffer_scale scale
        sendMsg surface #commit
      present = do
        latest <- atomically $ do
          scale <- (.sBufferScale) <$> readTVar compositorSurface.state
          queued <- readTVar compositorSurface.queue
          scale <$ check (scale == 3 || not (null queued))
        unless (latest == 3) $ do
          env <- asCompositor s getConnectionEnv
          atomically $ clearFifoBarrier env compositorSurface
          present
  pure . void $ concurrently commits ("compositor", present)

-- | Destroying a subsurface takes it out of its parent's stack and out of the parent's queued updates in one
-- transaction, so a queued update the compositor applies at the same time does not bring it back.
destroyedSubsurface :: Race
destroyedSubsurface = do
  s <- session
  (subsurface, parent, child, fifo) <- asClient s $ do
    wl_compositor <- bindToInterface Wl_compositor s.registry
    subcompositor <- bindToInterface Wl_subcompositor s.registry
    manager <- bindToInterface Wp_fifo_manager_v1 s.registry
    parent <- newObject wl_compositor #create_surface
    child <- newObject wl_compositor #create_surface
    subsurface <- newObject subcompositor $ #get_subsurface child.ref parent.ref
    fifo <- newObject manager $ #get_fifo parent.ref
    -- Raise the parent's barrier, so its next update waits.
    sendMsg fifo #set_barrier
    sendMsg parent #commit
    pure (subsurface, parent, child, fifo)
  settle s
  compositorParent :: WlSurface <- compositorSide s parent.ref
  -- The next update puts the child above its parent.
  atomicModifyIORef' compositorParent.pendingState $ \cu -> (cu{cuSubsurfaces = Just SubsurfaceStack{above = pure child.ref, below = mempty}}, ())
  asClient s $ sendMsg fifo #wait_barrier >> sendMsg parent #commit
  settle s
  queued <- readTVarIO compositorParent.queue
  assertTrue "the update does not wait" $ length queued == 1
  pure $ do
    let present = asCompositor s getConnectionEnv >>= \env -> atomically $ clearFifoBarrier env compositorParent
    _ <- concurrently (asClient s $ sendMsg subsurface #destroy) ("compositor", present)
    settle s
    current <- (.sSubsurfaces) <$> readTVarIO compositorParent.state
    queuedAfter <- readTVarIO compositorParent.queue
    let stacks = current : [stack | DesyncContentUpdate cu <- toList queuedAfter, Just stack <- [cu.cuSubsurfaces]]
    assertTrue "the destroyed subsurface is in its parent's stack" $ all (\stack -> child.ref `notElem` (stack.above <> stack.below)) stacks

-- }}}

-- Data devices {{{

-- | A data device, two data sources and a surface.
dataDevice :: Session -> IO (WlDataDevice, WlDataSource, WlDataSource, WlSurface)
dataDevice s = do
  objects <- asClient s $ do
    seat <- bindToInterface Wl_seat s.registry
    manager <- bindToInterface Wl_data_device_manager s.registry
    wl_compositor <- bindToInterface Wl_compositor s.registry
    (,,,)
      <$> newObject manager (#get_data_device seat.ref)
      <*> newObject manager #create_data_source
      <*> newObject manager #create_data_source
      <*> newObject wl_compositor #create_surface
  objects <$ settle s

setSelectionAtOnce :: Race
setSelectionAtOnce = do
  s <- session
  (device, source1, source2, _) <- dataDevice s
  let select source serial = asClient s . sendMsg device $ #set_selection (Just source.ref) serial
  pure . void $ concurrently (select source1 1) ("thread-2", select source2 2)

-- | Starting a drag while one is on is refused.
startDragAtOnce :: Race
startDragAtOnce = do
  s <- session
  (device, source1, source2, surface) <- dataDevice s
  let drag source serial =
        asClient s (sendMsg device $ #start_drag (Just source.ref) surface.ref Nothing serial)
          `catch` \(ErrorCall _) -> pass -- The other drag started first.
  pure . void $ concurrently (drag source1 1) ("thread-2", drag source2 2)

-- | Once the client hands a data source over with @set_selection@, sayland owns it: the event loop destroys it on
-- @wl_data_source.cancelled@, and the client's own destroy is rejected whenever it comes, so it is never sent twice.
cancelledSource :: Race
cancelledSource = do
  warnings <- newTVarIO []
  let recordWarnings logger =
        logger
          { minLevel = min LogWarn logger.minLevel
          , write = \level client text -> do
              when (level >= LogWarn) . atomically $ modifyTVar' warnings (text :)
              when (level >= logger.minLevel) $ logger.write level client text
          }
  s <- listening (\c -> c{serverLogger = recordWarnings c.serverLogger}) >>= connecting id
  (device, source, _, _) <- dataDevice s
  asClient s . sendMsg device $ #set_selection (Just source.ref) 1
  settle s
  compositorSource :: WlDataSource <- compositorSide s source.ref
  pure $ do
    let destroy = (False <$ asClient s (sendMsg source #destroy)) `catch` \(_ :: InvalidMessage) -> pure True
    (rejected, _) <- concurrently destroy ("compositor", asCompositor s $ sendMsg compositorSource Event_wl_data_source_cancelled)
    -- The first settle waits for the event loop to handle the cancel, the second for the compositor to handle the
    -- destroy the event loop sent then.
    settle s >> settle s
    rejected @?= True
    readTVarIO warnings >>= (@?= [])

-- }}}

-- | @wl_output.done@ applies the properties sent since the last one, atomically, as the protocol says. But it writes them
-- to an 'IORef' each, so a client thread reading two can see one from before a @done@ and one from after.
outputDone :: Race
outputDone = do
  s <- session
  output <- asClient s $ bindToInterface Wl_output s.registry
  settle s
  compositorOutput :: WlOutput <- compositorSide s output.ref
  let announce make size = asCompositor s $ do
        sendMsg compositorOutput $ Event_wl_output_geometry 0 0 0 0 #unknown make [wl|model|] #normal
        sendMsg compositorOutput $ Event_wl_output_mode (Enum_wl_output_mode True False) size size 60000
        sendMsg compositorOutput Event_wl_output_done
      look = do
        geometry <- readIORef output.outputGeometry
        mode <- readIORef output.outputMode
        assertTrue "the output's make and mode come from different wl_output.done" $ (geometry.make == [wl|second|]) == (mode.modeWidth == 2)
  announce [wl|first|] 1
  settle s
  pure . void $ concurrently look ("compositor", announce [wl|second|] 2)

-- | Group membership is changed in transactions that check the group and the workspace are alive, so it agrees both
-- ways after every step, while the client destroys the group as the compositor moves the workspace.
workspaces :: Race
workspaces = do
  s <- session
  manager <- asClient s $ bindToInterface Ext_workspace_manager_v1 s.registry
  settle s
  compositorManager :: ExtWorkspaceManagerV1 <- compositorSide s manager.ref
  (compositorGroup, compositorWorkspace) <- asCompositor s $ do
    group <- newObject compositorManager Event_ext_workspace_manager_v1_workspace_group
    workspace <- newObject compositorManager Event_ext_workspace_manager_v1_workspace
    sendMsg group $ Event_ext_workspace_group_handle_v1_workspace_enter workspace.ref
    pure (group, workspace)
  settle s
  group :: ExtWorkspaceGroupHandleV1 <- clientSide s compositorGroup.ref
  workspace :: ExtWorkspaceHandleV1 <- clientSide s compositorWorkspace.ref
  liftConc . registerInvariant $ do
    inGroup <- any (\w -> w.ref == workspace.ref) <$> inspectTVar group.groupWorkspaces
    hasGroup <- any (\g -> g.ref == group.ref) <$> inspectTVar workspace.workspaceGroups
    when (inGroup /= hasGroup) . throwM $ ErrorCall "the group and the workspace disagree on whether it is in the group"
  let move = unlessDestroyed . asCompositor s $ do
        sendMsg compositorGroup $ Event_ext_workspace_group_handle_v1_workspace_leave compositorWorkspace.ref
        sendMsg compositorGroup $ Event_ext_workspace_group_handle_v1_workspace_enter compositorWorkspace.ref
  pure $ concurrently (asClient s $ sendMsg group #destroy) ("compositor", move) >> settle s

-- | Fails unless the two descriptors are for one file.
sameFile :: Fd -> Fd -> IO ()
sameFile received sent = do
  expected <- fdInode sent
  fdInode received >>= (@?= expected)

-- vim: foldmethod=marker
