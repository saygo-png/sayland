-- | Description : Sending and receiving Wayland messages over a Unix socket.
module Sayland.Internal.Connection (module Sayland.Internal.Connection) where

import Data.Binary (Word16)
import Data.ByteString qualified as BS
import Data.String
import Sayland.Internal.Seam (Fd, IO, Socket, doesFileExist, lookupEnv, send)
import Sayland.Internal.Wire
import System.FilePath
import Prelude hiding (IO)

-- | Send one message to an object, along with any file descriptors the `WirePut` puts.
sendRaw :: Socket -> AnyObjectID -> Word16 -> WirePut () -> IO ()
sendRaw sock oid opcode put = uncurry (sendEncoded sock oid opcode) (runWirePut put)

-- | Send one message to an object, given its encoded arguments and the file descriptors to send along with them.
sendEncoded :: Socket -> AnyObjectID -> Word16 -> BS.ByteString -> [Fd] -> IO ()
sendEncoded sock oid opcode body = send sock (encodeMessage oid opcode body)

-- | Get an absolute socket path based from @XDG_RUNTIME_DIR@.
getSocketPath :: IO (Maybe String) -> IO (Maybe FilePath)
getSocketPath = liftA2 (liftA2 (</>)) $ lookupEnv "XDG_RUNTIME_DIR"

-- | Find an already existing socket, if @WAYLAND_DISPLAY@ does not exist.
openSocketName :: IO (Maybe String)
openSocketName = findSocketName doesFileExist

-- | Find a not already existing and valid socket name.
-- Does NOT care about @WAYLAND_DISPLAY@
availableSocketName :: IO (Maybe String)
availableSocketName = scanRuntimeDir (fmap not . doesFileExist)

-- | Find a socket name by predicate.
-- Short circuits if @WAYLAND_DISPLAY@ exists, ignoring the predicate.
findSocketName :: (FilePath -> IO Bool) -> IO (Maybe String)
findSocketName isAccepted = lookupEnv "WAYLAND_DISPLAY" `orElse'` scanRuntimeDir isAccepted
  where
    -- Run the second action only if the first yields Nothing.
    orElse' :: IO (Maybe a) -> IO (Maybe a) -> IO (Maybe a)
    orElse' a b = a >>= maybe b (pure . Just)

-- | Find a socket name by predicate, scanning @XDG_RUNTIME_DIR@.
scanRuntimeDir :: (FilePath -> IO Bool) -> IO (Maybe String)
scanRuntimeDir isAccepted =
  lookupEnv "XDG_RUNTIME_DIR"
    >>= maybe (pure Nothing) (\dir -> firstMatch (isAccepted . (dir </>)) candidates)
  where
    candidates :: [String] = ["wayland-" <> fromString (show i) | i <- [0 .. 99 :: Int]]

    -- First element satisfying the predicate, stopping on the first match.
    firstMatch :: (a -> IO Bool) -> [a] -> IO (Maybe a)
    firstMatch p =
      foldr (\x rest -> p x >>= \ok -> if ok then pure (Just x) else rest) (pure Nothing)
