-- | Description : A compositor and its client from this library, on the simulated kernel.
module Harness (module Harness) where

import Control.Monad (unless, void)
import Control.Monad.Reader (runReaderT)
import Data.Foldable (for_)
import Data.Map qualified as Map
import Sayland
import Sayland.Internal.Prelude
import Sayland.Internal.Seam (SomeException, catch, displayException, forkN, readTMVar, try)

table :: ProtocolTable
table = waylandTable <> xdg_shellTable <> fifo_v1Table <> ext_workspace_v1Table

-- | A client connected to a compositor of its own, with the registry's globals received.
data Session = Session
  { compositor :: ServerEnv
  , client :: WaylandEnv Client
  , server :: WaylandEnv Server
  -- ^ The compositor's connection to the client.
  , display :: WlDisplay
  , registry :: WlRegistry
  , loopEnded :: TMVar SomeException
  -- ^ Filled when the client's event loop ends, which it only does with an exception.
  }

-- | A compositor, changed as given, accepting clients in a thread named @accept@.
listening :: (ServerEnv -> ServerEnv) -> IO ServerEnv
listening change = do
  compositor <- change <$> waylandServerSetup table
  compositor <$ forkN "accept" (listenForClients compositor)

-- | Connect a client, whose connection logs with the logger changed as given, and run its event loop in a thread
-- named @client-loop@.
connecting :: (Logger -> Logger) -> ServerEnv -> IO Session
connecting change compositor = do
  ClientEnv conn <- waylandSetup table
  let client = ClientEnv conn{logger = change conn.logger}
  loopEnded <- newEmptyTMVarIO
  _ <- forkN "client-loop" $ runReaderT (clientLoop conn.connectionSocket) client `catch` (atomically . putTMVar loopEnded)
  (display, registry) <- flip runReaderT client $ do
    display <- getWlDisplay
    (display,) <$> newObject display #get_registry
  server <-
    atomically
      $ readTVar compositor.clients
      >>= \clients -> case Map.toList clients of
        [(serial, conn')] -> pure $ ClientServerEnv compositor conn' serial
        _ -> retry
  let s = Session{compositor, client, server, display, registry, loopEnded}
  s <$ settle s

session :: IO Session
session = listening id >>= connecting id

-- | Wait until the compositor handled every request sent before, and the client the events it sent back.
-- Fails if the client's connection ends.
settle :: Session -> IO ()
settle s = do
  callback <- asClient s $ newObject s.display #sync
  ended <- atomically $ (Nothing <$ (readTVar callback.done >>= check)) `orElse` (Just <$> readTMVar s.loopEnded)
  for_ ended $ \e -> failTest $ "the connection ended: " <> displayException e

asClient :: Session -> Wayland Client a -> IO a
asClient s act = runReaderT act s.client

asCompositor :: Session -> Wayland Server a -> IO a
asCompositor s act = runReaderT act s.server

-- | Send something the peer may have destroyed the target of meanwhile, which is then not sent.
unlessDestroyed :: IO () -> IO ()
unlessDestroyed act = act `catch` \(_ :: DestroyedObject) -> pass

-- | The compositor's object for one the client has, after a `settle`.
compositorSide :: (Object o) => Session -> ObjRef (IfaceOf o) -> IO o
compositorSide s ref = asCompositor s (getInterface ref.refID) >>= maybe (failTest $ "the compositor has no " <> show (toObjectID ref)) pure

-- | The client's object for one the compositor has, after a `settle`.
clientSide :: (Object o) => Session -> ObjRef (IfaceOf o) -> IO o
clientSide s ref = asClient s (getInterface ref.refID) >>= maybe (failTest $ "the client has no " <> show (toObjectID ref)) pure

-- | Run an action in this thread and another in a thread of the given name, at once, and wait for both. What the other
-- thread throws is rethrown here.
concurrently :: IO a -> (String, IO b) -> IO (a, b)
concurrently here (name, there) = do
  done <- newEmptyTMVarIO
  _ <- forkN name $ try there >>= atomically . putTMVar done
  a <- here
  (a,) <$> (atomically (readTMVar done) >>= either (throwIO @SomeException) pure)

-- | Two threads doing the same at once.
twice :: IO a -> IO ()
twice act = void $ concurrently act ("thread-2", act)

newtype TestFailure = TestFailure String
  deriving stock (Show)

instance Exception TestFailure where
  displayException (TestFailure message) = message

failTest :: String -> IO a
failTest = throwIO . TestFailure

assertTrue :: String -> Bool -> IO ()
assertTrue message ok = unless ok $ failTest message

(@?=) :: (Eq a, Show a) => a -> a -> IO ()
actual @?= expected = assertTrue ("expected: " <> show expected <> "\n but got: " <> show actual) (actual == expected)

infix 1 @?=
