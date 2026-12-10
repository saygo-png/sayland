-- | Description : A client that opens an xdg toplevel and draws a rainbow into it.
module Main (main) where

import Control.Concurrent.STM (writeTMVar)
import Control.Exception
import Data.ByteString (hPut)
import DemoUtils
import Relude
import Sayland
import System.Posix
import System.Random

table :: ProtocolTable
table = waylandTable <> xdg_shellTable

main :: IO ()
main = withWaylandClient table program

program :: Wayland Client ()
program = do
  waylandEnv@(ClientEnv env) <- ask

  display <- getWlDisplay
  registry <- newObject display #get_registry

  -- Round trip, so the registry has advertised its globals before binding to them.
  roundtrip

  putStrLn "Binding to required interfaces..."
  wl_shm <- bindToInterface Wl_shm registry
  wl_compositor <- bindToInterface Wl_compositor registry
  xdg_wm_base <- bindToInterface Xdg_wm_base registry

  surface <- newObject wl_compositor #create_surface
  xdg_surface <- newObject xdg_wm_base $ \i -> #get_xdg_surface i surface.wlid
  _xdg_toplevel <- newObject xdg_surface #get_toplevel

  configured <- liftIO newEmptyTMVarIO
  modifyIORef env.eventHandlers $ (:) $ HandleAfter $ \_oid -> \case
    (Event_xdg_surface_configure _) -> do
      atomically $ writeTMVar configured ()
  sendMsg surface #commit
  atomically $ takeTMVar configured
  bufferWidth <- newIORef 512
  bufferHeight <- newIORef 512
  shm_pool_rand :: Int <- randomIO
  let colorChannels :: Int32 = 4
  let
    makeSharedMemoryObject = shmOpen ("basic-window" <> show shm_pool_rand) (ShmOpenFlags True True False True) (foldl' unionFileModes ownerWriteMode [ownerReadMode])
    useSharedMemoryObject fileDescriptor =
      usingReaderT waylandEnv $ do
        bw <- readIORef bufferWidth
        bh <- readIORef bufferHeight
        let frameSize = bw * bh * colorChannels
        liftIO . setFdSize fileDescriptor $ fromIntegral frameSize
        wl_shm_pool <- newObject wl_shm $ \i -> #create_pool i fileDescriptor frameSize
        wl_buffer <- newObject wl_shm_pool $ \i -> #create_buffer i 0 bw bh (bw * colorChannels) #argb8888
        fileHandle <- liftIO $ fdToHandle fileDescriptor

        liftIO $ hPut fileHandle $ rainbowImage bw bh
        liftIO $ hFlush fileHandle
        sendMsg surface $ #attach (Just wl_buffer.wlid) 0 0
        sendMsg surface #commit
        -- Keep the window up until the compositor goes away.
        untilDisconnected

  liftIO . void $ bracket makeSharedMemoryObject (const $ shmUnlink $ "basic-window" <> show shm_pool_rand) useSharedMemoryObject
