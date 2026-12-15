-- | Description : Internal custom Prelude.
--
-- Not meant for use by users of the library. It is here to avoid a whole Relude dependency.
-- Some of the module is directly copy pasted from Relude.
-- It is an exposed module in case someone does find some use in them.
module Sayland.Internal.Prelude (
  module Sayland.Internal.Prelude,
  module Prelude,

  -- * From "Sayland.Internal.Seam"
  IO,
  MonadIO (..),
  Exception,
  forkIO,
  IORef,
  mkWeakIORef,
  atomicSwapIORef,
  MVar,
  modifyMVar,
  Unique,
  newUnique,
  STM,
  check,
  retry,
  orElse,
  TVar,
  newTVar,
  readTVar,
  writeTVar,
  modifyTVar,
  modifyTVar',
  stateTVar,
  swapTVar,
  TMVar,
  newEmptyTMVar,
  putTMVar,
  tryReadTMVar,
  tryTakeTMVar,
  writeTMVar,
  TQueue,
  newTQueue,
  readTQueue,
  writeTQueue,
  flushTQueue,
) where

import Control.Monad (void)
import GHC.Stack (HasCallStack)
import Sayland.Internal.Seam (Exception, IO, IORef, MVar, MonadIO (..), STM, TMVar, TQueue, TVar, Unique, atomicSwapIORef, check, flushTQueue, forkIO, mkWeakIORef, modifyMVar, modifyTVar, modifyTVar', newEmptyTMVar, newTQueue, newTVar, newUnique, orElse, putTMVar, readTQueue, readTVar, retry, stateTVar, swapTVar, tryReadTMVar, tryTakeTMVar, writeTMVar, writeTQueue, writeTVar)
import Sayland.Internal.Seam qualified as S
import Prelude hiding (IO)

-- | lifted 'throwIO'.
throwIO :: (HasCallStack, Exception e, MonadIO m) => e -> m a
throwIO = liftIO . S.throwIO
{-# INLINE throwIO #-}
{-# SPECIALIZE throwIO :: (HasCallStack, Exception e) => e -> IO a #-}

-- | Lifted to 'MonadIO' version of 'Control.Monad.STM.atomically'.
atomically :: (MonadIO m) => STM a -> m a
atomically = liftIO . S.atomically
{-# INLINE atomically #-}
{-# SPECIALIZE atomically :: STM a -> IO a #-}

-- | Lifted `atomicModifyIORef'`
atomicModifyIORef' :: (MonadIO m) => IORef a -> (a -> (a, b)) -> m b
atomicModifyIORef' ref how = liftIO $ S.atomicModifyIORef' ref how
{-# INLINE atomicModifyIORef' #-}
{-# SPECIALIZE atomicModifyIORef' :: IORef a -> (a -> (a, b)) -> IO b #-}

-- | Lifted `Data.IORef.atomicWriteIORef`.
atomicWriteIORef :: (MonadIO m) => IORef a -> a -> m ()
atomicWriteIORef ref what = liftIO $ S.atomicWriteIORef ref what
{-# INLINE atomicWriteIORef #-}
{-# SPECIALIZE atomicWriteIORef :: IORef a -> a -> IO () #-}

-- | Lifted `readIORef`
readIORef :: (MonadIO m) => IORef a -> m a
readIORef = liftIO . S.readIORef
{-# INLINE readIORef #-}
{-# SPECIALIZE readIORef :: IORef a -> IO a #-}

-- | Lifted `newIORef`
newIORef :: (MonadIO m) => a -> m (IORef a)
newIORef = liftIO . S.newIORef
{-# INLINE newIORef #-}
{-# SPECIALIZE newIORef :: a -> IO (IORef a) #-}

-- | Lifted `newTVarIO`
newTVarIO :: (MonadIO m) => a -> m (TVar a)
newTVarIO = liftIO . S.newTVarIO
{-# INLINE newTVarIO #-}
{-# SPECIALIZE newTVarIO :: a -> IO (TVar a) #-}

-- | Lifted `newEmptyTMVarIO`
newEmptyTMVarIO :: (MonadIO m) => m (TMVar a)
newEmptyTMVarIO = atomically S.newEmptyTMVar
{-# INLINE newEmptyTMVarIO #-}
{-# SPECIALIZE newEmptyTMVarIO :: IO (TMVar a) #-}

-- | Lifted `readTVarIO`
readTVarIO :: (MonadIO m) => TVar a -> m a
readTVarIO = liftIO . S.readTVarIO
{-# INLINE readTVarIO #-}
{-# SPECIALIZE readTVarIO :: TVar a -> IO a #-}

-- | Lifted version of 'Control.Concurrent.MVar.putMVar'.
putMVar :: (MonadIO m) => MVar a -> a -> m ()
putMVar m a = liftIO $ S.putMVar m a
{-# INLINE putMVar #-}
{-# SPECIALIZE putMVar :: MVar a -> a -> IO () #-}

-- | Lifted version of 'Control.Concurrent.MVar.takeMVar'.
takeMVar :: (MonadIO m) => MVar a -> m a
takeMVar a = liftIO $ S.takeMVar a
{-# INLINE takeMVar #-}
{-# SPECIALIZE takeMVar :: MVar a -> IO a #-}

-- | Lifted to version of 'Control.Concurrent.MVar.newMVar'.
newMVar :: (MonadIO m) => a -> m (MVar a)
newMVar = liftIO . S.newMVar
{-# INLINE newMVar #-}
{-# SPECIALIZE newMVar :: a -> IO (MVar a) #-}

-- | Lifted to version of 'Control.Concurrent.MVar.newEmptyMVar'.
newEmptyMVar :: (MonadIO m) => m (MVar a)
newEmptyMVar = liftIO S.newEmptyMVar
{-# INLINE newEmptyMVar #-}
{-# SPECIALIZE newEmptyMVar :: IO (MVar a) #-}

-- | Lifted version of 'Control.Concurrent.MVar.tryTakeMVar'.
tryTakeMVar :: (MonadIO m) => MVar a -> m (Maybe a)
tryTakeMVar = liftIO . S.tryTakeMVar
{-# INLINE tryTakeMVar #-}
{-# SPECIALIZE tryTakeMVar :: MVar a -> IO (Maybe a) #-}

-- | Like `tryTakeMVar`, but discards the value.
tryTakeMVar_ :: (MonadIO m) => MVar a -> m ()
tryTakeMVar_ = void . liftIO . S.tryTakeMVar
{-# INLINE tryTakeMVar_ #-}
{-# SPECIALIZE tryTakeMVar_ :: MVar a -> IO () #-}

-- | Alias for `pure ()`
pass :: (Applicative f) => f ()
pass = pure ()
{-# INLINE pass #-}
