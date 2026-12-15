{-# LANGUAGE CApiFFI #-}

-- | Description : What Sayland asks of the scheduler and the kernel.
--
-- Sayland takes these from here, not from base, @stm@, @network@, @unix@ or @shared-memory@, so that a test build can
-- swap this module for a simulation.
module Sayland.Internal.Seam (
  -- * Threads
  IO,
  MonadIO (..),
  forkIO,
  forkFinally,
  myThreadId,
  killThread,
  throwTo,
  threadDelay,

  -- * Mutable variables
  MVar,
  newMVar,
  newEmptyMVar,
  takeMVar,
  tryTakeMVar,
  putMVar,
  modifyMVar,
  IORef,
  newIORef,
  readIORef,
  atomicWriteIORef,
  atomicModifyIORef',
  atomicSwapIORef,
  mkWeakIORef,
  Unique,
  newUnique,

  -- * Transactions
  STM,
  atomically,
  retry,
  orElse,
  check,
  TVar,
  newTVar,
  newTVarIO,
  readTVar,
  readTVarIO,
  writeTVar,
  modifyTVar,
  modifyTVar',
  stateTVar,
  swapTVar,
  TMVar,
  newEmptyTMVar,
  putTMVar,
  writeTMVar,
  tryReadTMVar,
  tryTakeTMVar,
  TQueue,
  newTQueue,
  readTQueue,
  writeTQueue,
  flushTQueue,

  -- * Exceptions
  Exception (..),
  SomeException,
  IOException,
  ErrorCall (..),
  AsyncException (..),
  throwIO,
  evaluate,
  try,
  catch,
  catchJust,
  mask,
  bracket,
  finally,
  onException,

  -- * Unix stream sockets
  Socket,
  listenAt,
  connectTo,
  accept,
  close,
  shutdown,
  send,
  recv,

  -- * File descriptors
  Fd,
  closeFd,
  dupCloexec,
  setFdSize,

  -- * Shared memory
  Mapping,
  MmapException (..),
  mapShared,
  readMapped,

  -- * Files and the environment
  doesFileExist,
  removeLink,
  lookupEnv,

  -- * Handles
  Handle,
  stderr,
  hPut,
  hIsTerminalDevice,
) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad.IO.Class (MonadIO (..))
import Data.ByteString (hPut)
import Data.ByteString qualified as BS
import Data.IORef
import Data.Maybe (mapMaybe)
import Data.Unique (Unique, newUnique)
import Foreign (ForeignPtr, castPtr, nullPtr)
import Foreign.C
import Foreign.Concurrent qualified as Concurrent
import GHC.IORef (atomicSwapIORef)
import MMAP (MmapException (..), mapPrivate, mkMmapFlags, mmap, munmap, protRead, protWrite)
import MMAP qualified
import Network.Socket (Family (AF_UNIX), SockAddr (SockAddrUnix), Socket, SocketType (Stream), close, decodeCmsg, defaultProtocol)
import Network.Socket qualified as N
import Network.Socket.ByteString (recvMsg, sendAll, sendManyWithFds)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.IO (Handle, hIsTerminalDevice, stderr)
import System.Posix (Fd (Fd), closeFd, removeLink, setFdSize)
import Prelude

-- Unix stream sockets {{{

-- | A new socket listening at a path. Its file is removed again if listening fails.
listenAt :: FilePath -> IO Socket
listenAt path = bracketOnError (N.socket AF_UNIX Stream defaultProtocol) close $ \sock -> do
  N.bind sock $ SockAddrUnix path
  N.listen sock 128 `onException` removeLink path
  pure sock

-- | A new socket connected to the one listening at a path.
connectTo :: FilePath -> IO Socket
connectTo path = bracketOnError (N.socket AF_UNIX Stream defaultProtocol) close $ \sock -> sock <$ N.connect sock (SockAddrUnix path)

-- | Accept the next connection to a listening socket.
accept :: Socket -> IO Socket
accept = fmap fst . N.accept

-- | Shut down both directions of a connected socket.
shutdown :: Socket -> IO ()
shutdown sock = N.shutdown sock N.ShutdownBoth

-- | Send all the bytes, and file descriptors along with them.
send :: Socket -> BS.ByteString -> [Fd] -> IO ()
send sock bytes = \case
  [] -> sendAll sock bytes
  fds -> sendManyWithFds sock [bytes] fds

-- | Receive some bytes, and any file descriptors sent along with them, close-on-exec.
-- No bytes means the peer closed the connection.
recv :: Socket -> IO (BS.ByteString, [Fd])
recv sock = do
  (_, bytes, cmsgs, _flags) <- recvMsg sock 4096 4096 (fromIntegral msgCmsgCloexec)
  pure (bytes, concat $ mapMaybe decodeCmsg cmsgs)

-- }}}

-- File descriptors {{{

-- The fds a peer sends, and the ones a connection copies, are close-on-exec. Without it, they stay open in every
-- program this process starts.

-- | Duplicate a file descriptor, close-on-exec.
dupCloexec :: Fd -> IO Fd
dupCloexec (Fd fd) = Fd <$> throwErrnoIfMinus1Retry "dupCloexec" (fcntl fd fDupfdCloexec 0)

foreign import capi "sys/socket.h value MSG_CMSG_CLOEXEC" msgCmsgCloexec :: CInt

foreign import capi "fcntl.h value F_DUPFD_CLOEXEC" fDupfdCloexec :: CInt

foreign import capi "fcntl.h fcntl" fcntl :: CInt -> CInt -> CInt -> IO CInt

-- }}}

-- Shared memory {{{

-- | A mapping of a file, unmapped once nothing holds it.
type Mapping = ForeignPtr ()

-- | Map a file read/write and shared. Throws t'MmapException' if it can't be mapped.
mapShared :: Fd -> Int -> IO Mapping
mapShared fd size = do
  raw <- mmap nullPtr (fromIntegral size) (protRead <> protWrite) (mkMmapFlags MMAP.mapShared mempty) fd 0
  Concurrent.newForeignPtr raw $ munmap raw (fromIntegral size)

-- | The first bytes of a file, read through a private mapping. Throws t'MmapException' if it can't be mapped.
readMapped :: Fd -> Int -> IO BS.ByteString
readMapped fd size =
  bracket (mmap nullPtr (fromIntegral size) protRead (mkMmapFlags mapPrivate mempty) fd 0) (\ptr -> munmap ptr (fromIntegral size)) $
    \ptr -> BS.packCStringLen (castPtr ptr, size)

-- }}}

-- vim: foldmethod=marker
