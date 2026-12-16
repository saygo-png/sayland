-- | Description : Tasty tests that explore the interleavings of a race with dejafu, and explain one that fails.
--
-- A race that fails is explored again with @WAYLAND_DEBUG=1@, as logging takes steps and makes exploring slower. Then
-- it replays the failing interleaving and shows each run of a thread in it, why the run ended, and the lines it logged:
-- the messages it sent and received. With @RACE_TRACE@ set, it also shows every step.
module RaceTest (
  Race,
  raceTest,
  knownRace,
  Exploration (..),
  defaultExploration,
  randomInterleavings,
  raceTestWith,
) where

import Control.Monad.IO.Class qualified as Base
import Data.ByteString.Char8 qualified as BS
import Data.Either (isLeft)
import Data.Function (on)
import Data.IORef qualified as Base
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe, isJust)
import Sayland.Internal.Prelude
import Sayland.Internal.Seam (Kernel, KernelConfig (..), displayException, newKernel, runIO)
import System.Environment qualified as Base
import System.Random (mkStdGen)
import Systematic (runSCTWithSettings)
import Test.DejaFu (Settings, set, systematically, withSetup)
import Test.DejaFu.Conc (Condition (..), Program, Scheduler (..), WithSetup, runConcurrent, showCondition)
import Test.DejaFu.Settings (defaultBounds, defaultMemType, fromWayAndMemType, lsafeIO, lsimplify, lway, randomly)
import Test.DejaFu.Types (Decision (..), Id (..), ThreadAction (..), ThreadId (..), Trace, initialThread)
import Test.Tasty (TestName, TestTree)
import Test.Tasty.Providers (IsTest (..), singleTest, testFailed, testPassed)
import Prelude qualified as Base (IO)

-- | A setup, run once with each thread running until it blocks, which gives the race whose interleavings dejafu
-- explores.
type Race = IO (IO ())

-- | How to explore a race.
data Exploration = Exploration
  { settings :: Settings Base.IO ()
  , socketBuffer :: Maybe Int
  -- ^ How many bytes a socket holds. See t'KernelConfig'.
  , known :: Bool
  -- ^ The library is known to lose the race, so the test passes while some interleaving fails.
  }

-- | Systematic exploration, bounded as dejafu bounds it by default, under total store order. Failing interleavings
-- are simplified, to show as few preemptions as dejafu can find. Logging is the only lifted 'Base.IO', and it does not
-- change what the threads do, so dejafu may take it to be thread-safe.
defaultExploration :: Exploration
defaultExploration =
  Exploration
    { settings = set lsafeIO True . set lsimplify True $ fromWayAndMemType (systematically defaultBounds) defaultMemType
    , socketBuffer = Nothing
    , known = False
    }

-- | Explore that many random interleavings instead, for races too big to explore systematically. The generator has a
-- fixed seed, so each run tries the same ones.
randomInterleavings :: Int -> Exploration -> Exploration
randomInterleavings n exploration = exploration{settings = set lway (randomly (mkStdGen 42) n) exploration.settings}

-- | A test that no interleaving of the race throws or deadlocks.
raceTest :: TestName -> Race -> TestTree
raceTest = raceTestWith defaultExploration

-- | A test of a race the library is known to lose. It passes while it loses it, and fails once it no longer does.
knownRace :: TestName -> Race -> TestTree
knownRace = raceTestWith defaultExploration{known = True}

raceTestWith :: Exploration -> TestName -> Race -> TestTree
raceTestWith exploration name = singleTest name . RaceTest exploration

data RaceTest = RaceTest Exploration Race

instance IsTest RaceTest where
  testOptions = pure []

  run _ (RaceTest exploration setup) _ = do
    logged <- Base.newIORef []
    let config debug =
          KernelConfig
            { environment = ("XDG_RUNTIME_DIR", "/run/user/1000") : [("WAYLAND_DEBUG", "1") | debug]
            , stderrSink = \line -> Base.liftIO $ Base.modifyIORef logged (line :)
            , socketBuffer = exploration.socketBuffer
            }
        program debug = withSetup (newKernel (config debug) >>= \kernel -> (kernel,) <$> runIO kernel setup) $ \(kernel, race) ->
          Base.liftIO (Base.writeIORef logged []) >> runIO kernel race
        failing debug = filter (isLeft . fst) <$> runSCTWithSettings exploration.settings (program debug)
    failures <- failing False
    case (failures, exploration.known) of
      ([], False) -> pure $ testPassed ""
      ([], True) -> pure $ testFailed "the known race is gone: make this a raceTest"
      (_, True) -> pure $ testPassed "still loses the race"
      (_, False) ->
        failing True >>= \case
          [] -> pure $ testFailed "an interleaving fails, but none does with WAYLAND_DEBUG=1 to explain it"
          (outcome, interleaving) : more -> do
            explanation <- explain logged (program True) outcome interleaving
            pure . testFailed . List.unlines $ explanation <> ["(" <> show (length more) <> " more failing interleavings)" | not (null more)]

-- | Replay a failing interleaving, and show each run of a thread in it with the lines it logged.
explain :: Base.IORef [BS.ByteString] -> Program (WithSetup (Kernel, IO ())) Base.IO () -> Either Condition () -> Trace -> Base.IO [String]
explain logged program outcome interleaving = do
  _ <- runConcurrent replay defaultMemType (ranThreads interleaving) program
  -- The first lifted IO emptied the log, each one after wrote a line.
  lines' <- reverse <$> Base.readIORef logged
  let logSteps = drop 1 [i | (i, (_, _, LiftIO)) <- zip [0 :: Int ..] interleaving]
  everyStep <- isJust <$> Base.lookupEnv "RACE_TRACE"
  pure
    $ ["ended with: " <> either showOutcome (const "success") outcome, "interleaving:"]
    <> describeRuns interleaving (zip logSteps (BS.unpack <$> lines'))
    <> (if everyStep then "steps:" : zipWith step (ranThreads interleaving) interleaving else [])
  where
    showOutcome = \case
      UncaughtException e -> displayException e
      condition -> showCondition condition
    step thread (_, _, action) = "  " <> threadName thread <> ": " <> show action
    -- Run the threads in the order they ran in.
    replay = Scheduler $ \_ _ _ -> \case
      next : rest -> (Just next, rest)
      [] -> (Nothing, [])

-- | The thread that ran each step of a trace.
ranThreads :: Trace -> [ThreadId]
ranThreads = drop 1 . scanl ran initialThread
  where
    ran previous (decision, _, _) = case decision of
      Start t -> t
      SwitchTo t -> t
      Continue -> previous

-- | Each run of a thread, why it ended, and the lines it logged, given with the step that logged them:
--
-- > -- main runs 45 steps, until server-client-1 preempts it
-- >      -> wl_display#1.sync { callback: new id 4 }
describeRuns :: Trace -> [(Int, String)] -> [String]
describeRuns interleaving lines' = concat $ zipWith describe runs (drop 1 (Just <$> runs) <> [Nothing])
  where
    runs = NE.groupBy ((==) `on` (\(_, thread, _) -> thread)) $ List.zip3 [0 :: Int ..] (ranThreads interleaving) interleaving
    describe steps next =
      let (first, thread, _) = NE.head steps
          (lastStep, _, (_, _, action)) = NE.last steps
          count = length steps
          logged = [List.dropWhileEnd (== '\n') line | (i, line) <- lines', i >= first, i <= lastStep]
       in ("  -- " <> threadName thread <> " runs " <> show count <> (if count == 1 then " step" else " steps") <> ending action next)
            : (("       " <>) <$> logged)
    ending action = \case
      Just ((_, _, (SwitchTo t, _, _)) NE.:| _) -> ", until " <> threadName t <> " preempts it"
      _
        | "Blocked" `List.isPrefixOf` show action -> ", until it blocks"
        | "Stop" `List.isPrefixOf` show action -> ", until it ends"
        | "Throw" `List.isPrefixOf` show action -> ", until it throws"
        | otherwise -> ""

-- | The name a thread was forked with, or its number. Negative numbers are dejafu's memory commits.
threadName :: ThreadId -> String
threadName (ThreadId (Id name n)) = fromMaybe (if n < 0 then "a memory commit" else show n) name
