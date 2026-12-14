{-# LANGUAGE CApiFFI #-}

-- | Description : Close-on-exec for the file descriptors a connection receives and copies.
--
-- Without it, the fds a peer sends stay open in every program this process starts.
module Sayland.Internal.Cloexec (recvCloexec, dupCloexec) where

import Foreign.C
import Network.Socket (MsgFlag)
import System.Posix (Fd (Fd))
import Prelude

-- | The flag for @recvmsg@ that makes the fds it receives close-on-exec.
recvCloexec :: MsgFlag
recvCloexec = fromIntegral msgCmsgCloexec

-- | Duplicate a file descriptor, close-on-exec.
dupCloexec :: Fd -> IO Fd
dupCloexec (Fd fd) = Fd <$> throwErrnoIfMinus1Retry "dupCloexec" (fcntl fd fDupfdCloexec 0)

foreign import capi "sys/socket.h value MSG_CMSG_CLOEXEC" msgCmsgCloexec :: CInt

foreign import capi "fcntl.h value F_DUPFD_CLOEXEC" fDupfdCloexec :: CInt

foreign import capi "fcntl.h fcntl" fcntl :: CInt -> CInt -> CInt -> IO CInt
