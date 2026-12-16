{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Description : What Sayland asks of the scheduler and the kernel, simulated for dejafu.
--
-- The @dejafu@ build takes this module in place of the one in @seam/io@, with the same exports and a last section of its own,
-- so the library builds unchanged on top of it. Its 'IO' runs in dejafu's t'ConcIO', so dejafu sees every thread, lock and transaction and
-- can try the ways they interleave. A real system call would block dejafu's whole scheduler, so sockets, file
-- descriptors, files and the environment are simulated in a t'Kernel', one transaction per system call.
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

  -- * Only here: the simulated kernel, and what the race tests take
  Kernel,
  KernelConfig (..),
  newKernel,
  runIO,
  memfd,
  fdInode,
  liftConc,
  forkN,
  readTMVar,
  throwM,
) where

import Control.Concurrent.Classy hiding (IORef, MVar, STM, TMVar, TQueue, TVar, ThreadId)
import Control.Concurrent.Classy qualified as C
import Control.Exception (AsyncException (..), ErrorCall (..), Exception (..), IOException, SomeException)
import Control.Monad (unless, when)
import Control.Monad.Catch (MonadCatch, MonadMask, MonadThrow, bracket, catchJust, finally, onException, throwM, try)
import Control.Monad.Reader (ReaderT (..), asks, lift)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq (..), (|>))
import GHC.IO.Exception (IOErrorType (..), IOException (IOError))
import GHC.Stack (HasCallStack, withFrozenCallStack)
import System.Posix.Types (Fd (..), FileOffset)
import Test.DejaFu.Conc (ConcIO)
import Prelude hiding (IO)

-- The simulated kernel {{{

-- | The kernel the compositor and its clients share, like processes on one machine.
data Kernel = Kernel
  { config :: KernelConfig
  , sockets :: TVar (Map FilePath Socket)
  -- ^ The socket files, by path. Nothing else Sayland uses is in the filesystem.
  , fds :: TVar (Map Fd File)
  -- ^ The open file descriptors, of every process.
  , counter :: TVar Int
  -- ^ The next number for a file descriptor, a file or a t'Unique'.
  }

-- | How to make a t'Kernel'.
data KernelConfig = KernelConfig
  { environment :: [(String, String)]
  , stderrSink :: BS.ByteString -> ConcIO ()
  -- ^ Where what is written to stderr goes.
  , socketBuffer :: Maybe Int
  -- ^ How many bytes a socket holds before a send to it blocks. A real kernel holds hundreds of kilobytes, a small
  -- limit finds the deadlocks full buffers cause.
  }

newKernel :: KernelConfig -> ConcIO Kernel
newKernel config = C.atomically $ Kernel config <$> C.newTVar mempty <*> C.newTVar mempty <*> C.newTVar 3

-- | Run t'ConcIO' in 'IO', for what only dejafu offers, like its invariants.
liftConc :: ConcIO a -> IO a
liftConc = IO . lift

-- | Run 'IO' on a kernel.
runIO :: Kernel -> IO a -> ConcIO a
runIO kernel (IO act) = runReaderT act kernel

-- | A system call: one transaction on the kernel.
syscall :: (Kernel -> STM a) -> IO a
syscall call = IO (asks call) >>= atomically

fresh :: Kernel -> STM Int
fresh kernel = stateTVar kernel.counter $ \n -> (n, n + 1)

-- | The t'IOError' a system call failing this way gives.
failure :: IOErrorType -> String -> STM a
failure ty call = throwSTM $ IOError Nothing ty call (show ty) Nothing Nothing

badFd :: String -> STM a
badFd = failure InvalidArgument

-- }}}

-- Threads, transactions and mutable variables {{{

type role IO nominal

-- | dejafu's t'ConcIO', with the kernel at hand.
newtype IO a = IO (ReaderT Kernel ConcIO a)
  deriving (Functor, Applicative, Monad, MonadFail, MonadThrow, MonadCatch, MonadMask, MonadConc) via ReaderT Kernel ConcIO

class (Monad m) => MonadIO m where
  liftIO :: IO a -> m a

instance MonadIO IO where
  liftIO = id

instance (MonadIO m) => MonadIO (ReaderT r m) where
  liftIO = lift . liftIO

type ThreadId = C.ThreadId IO

type IORef = C.IORef IO

type MVar = C.MVar IO

type STM = C.STM IO

type TVar = C.TVar STM

type TMVar = C.TMVar STM

type TQueue = C.TQueue STM

forkIO :: IO () -> IO ThreadId
forkIO = fork

atomicSwapIORef :: IORef a -> a -> IO a
atomicSwapIORef ref new = atomicModifyIORef' ref (new,)

-- | Nothing is garbage collected here, so the finalizer never runs.
mkWeakIORef :: IORef a -> IO () -> IO ()
mkWeakIORef _ _ = pure ()

newtype Unique = Unique Int
  deriving newtype (Eq, Ord)

newUnique :: IO Unique
newUnique = Unique <$> syscall fresh

newTVarIO :: a -> IO (TVar a)
newTVarIO = newTVarConc

readTVarIO :: TVar a -> IO a
readTVarIO = readTVarConc

writeTMVar :: TMVar a -> a -> STM ()
writeTMVar var a = tryTakeTMVar var >> putTMVar var a

throwIO :: (HasCallStack, Exception e) => e -> IO a
throwIO = withFrozenCallStack throwM

evaluate :: a -> IO a
evaluate a = pure $! a

-- }}}

-- Unix stream sockets {{{

newtype Socket = Socket (TVar SocketState)

data SocketState
  = -- | With the connections not accepted yet, oldest first.
    Listening (Seq Socket)
  | -- | What it receives from, and what it sends to.
    Connected Pipe Pipe
  | Closed

-- | One direction of a connection.
data Pipe = Pipe
  { sent :: TVar (Seq (BS.ByteString, [File]))
  -- ^ The sends not received yet, oldest first, each with the files that arrive with its first byte.
  , open :: TVar Bool
  -- ^ False once either end shut it down. The receiver reads what is left, then the end of the stream.
  }

listenAt :: FilePath -> IO Socket
listenAt path = syscall $ \kernel -> do
  sock <- Socket <$> newTVar (Listening Empty)
  sock <$ modifyTVar' kernel.sockets (Map.insert path sock)

connectTo :: FilePath -> IO Socket
connectTo path = syscall $ \kernel ->
  readTVar kernel.sockets >>= \sockets -> case Map.lookup path sockets of
    Just (Socket listener) ->
      readTVar listener >>= \case
        Listening pending -> do
          toServer <- Pipe <$> newTVar Empty <*> newTVar True
          toClient <- Pipe <$> newTVar Empty <*> newTVar True
          server <- Socket <$> newTVar (Connected toServer toClient)
          writeTVar listener $ Listening (pending |> server)
          Socket <$> newTVar (Connected toClient toServer)
        _ -> failure NoSuchThing "connect"
    Nothing -> failure NoSuchThing "connect"

-- | Closing the socket while a thread waits here makes it fail, like GHC's IO manager does.
accept :: Socket -> IO Socket
accept (Socket sock) =
  syscall . const $
    readTVar sock >>= \case
      Listening Empty -> retry
      Listening (next :<| rest) -> next <$ writeTVar sock (Listening rest)
      _ -> badFd "accept"

-- | The peer reads what was sent, then the end of the stream, and its sends fail. Closing again does nothing.
close :: Socket -> IO ()
close = atomically . closeSTM
  where
    closeSTM (Socket sock) = do
      readTVar sock >>= \case
        Listening pending -> traverse_ closeSTM pending
        Connected input output -> writeTVar input.open False >> writeTVar output.open False
        Closed -> pure ()
      writeTVar sock Closed

shutdown :: Socket -> IO ()
shutdown (Socket sock) =
  syscall . const $
    readTVar sock >>= \case
      Connected input output -> writeTVar input.open False >> writeTVar output.open False
      _ -> badFd "shutdown"

-- | Blocks while the send would go over the buffer limit, unless the buffer is empty, so a send is never split.
send :: Socket -> BS.ByteString -> [Fd] -> IO ()
send (Socket sock) bytes sentFds = syscall $ \kernel ->
  readTVar sock >>= \case
    Connected _ output -> do
      open <- readTVar output.open
      unless open $ failure ResourceVanished "send"
      files <- traverse (lookupFd kernel "send") sentFds
      queued <- readTVar output.sent
      let buffered = sum $ BS.length . fst <$> queued
      when (maybe False (\limit -> not (null queued) && buffered + BS.length bytes > limit) kernel.config.socketBuffer) retry
      writeTVar output.sent (queued |> (bytes, files))
    _ -> badFd "send"

-- | What one send sent, up to 4096 bytes of it. Empty at the end of the stream.
recv :: Socket -> IO (BS.ByteString, [Fd])
recv (Socket sock) = syscall $ \kernel ->
  readTVar sock >>= \case
    Connected input _ ->
      readTVar input.sent >>= \case
        Empty -> readTVar input.open >>= \open -> if open then retry else pure ("", [])
        (bytes, files) :<| rest -> do
          let (now, later) = BS.splitAt 4096 bytes
          writeTVar input.sent $ if BS.null later then rest else (later, []) :<| rest
          (now,) <$> traverse (install kernel) files
    _ -> badFd "recv"

-- }}}

-- File descriptors {{{

-- | A file in memory, like one from @memfd_create@.
data File = File {inode :: Int, contents :: TVar BS.ByteString}

install :: Kernel -> File -> STM Fd
install kernel file = do
  fd <- Fd . fromIntegral <$> fresh kernel
  fd <$ modifyTVar' kernel.fds (Map.insert fd file)

lookupFd :: Kernel -> String -> Fd -> STM File
lookupFd kernel call fd = readTVar kernel.fds >>= maybe (badFd call) pure . Map.lookup fd

-- | A new file of that many zero bytes, and a descriptor for it.
memfd :: FileOffset -> IO Fd
memfd size = syscall $ \kernel -> do
  file <- File <$> fresh kernel <*> newTVar (BS.replicate (fromIntegral size) 0)
  install kernel file

-- | The number of the file a descriptor is for, which no other file has.
fdInode :: Fd -> IO Int
fdInode fd = syscall $ \kernel -> (.inode) <$> lookupFd kernel "fstat" fd

closeFd :: Fd -> IO ()
closeFd fd = syscall $ \kernel -> lookupFd kernel "close" fd >> modifyTVar' kernel.fds (Map.delete fd)

dupCloexec :: Fd -> IO Fd
dupCloexec fd = syscall $ \kernel -> lookupFd kernel "dup" fd >>= install kernel

setFdSize :: Fd -> FileOffset -> IO ()
setFdSize fd size = syscall $ \kernel -> do
  file <- lookupFd kernel "ftruncate" fd
  let n = fromIntegral size
  modifyTVar' file.contents $ \bytes -> BS.take n bytes <> BS.replicate (n - BS.length bytes) 0

-- }}}

-- Shared memory {{{

-- | Nothing in the library reads mapped memory, so a mapping is only the file.
newtype Mapping = Mapping File

data MmapException = MmapException
  deriving stock (Show)

instance Exception MmapException

mapShared :: Fd -> Int -> IO Mapping
mapShared fd _ = Mapping <$> mapped fd

readMapped :: Fd -> Int -> IO BS.ByteString
readMapped fd size = mapped fd >>= fmap (BS.take size) . readTVarIO . (.contents)

mapped :: Fd -> IO File
mapped fd = syscall (\kernel -> Map.lookup fd <$> readTVar kernel.fds) >>= maybe (throwIO MmapException) pure

-- }}}

-- Files, the environment and handles {{{

doesFileExist :: FilePath -> IO Bool
doesFileExist path = syscall $ \kernel -> Map.member path <$> readTVar kernel.sockets

removeLink :: FilePath -> IO ()
removeLink path = syscall $ \kernel -> do
  exists <- Map.member path <$> readTVar kernel.sockets
  unless exists $ failure NoSuchThing "unlink"
  modifyTVar' kernel.sockets (Map.delete path)

lookupEnv :: String -> IO (Maybe String)
lookupEnv name = IO $ asks (lookup name . (.config.environment))

data Handle = Stderr

stderr :: Handle
stderr = Stderr

hPut :: Handle -> BS.ByteString -> IO ()
hPut Stderr bytes = IO $ asks (.config.stderrSink) >>= lift . ($ bytes)

hIsTerminalDevice :: Handle -> IO Bool
hIsTerminalDevice _ = pure False

-- }}}

-- vim: foldmethod=marker
