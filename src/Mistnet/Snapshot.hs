-- | The one-shot snapshot: run a program under hdb to its stops, collect
-- the stack, the local variables and the values of expressions at each
-- stop, and end the run.
module Mistnet.Snapshot
  ( SnapshotRequest (..)
  , defaultSnapshot
  , SnapshotResult (..)
  , SnapshotEnd (..)
  , snapshotFailed
  , runSnapshot
  , runSnapshotWith
  ) where

import Data.Text (Text)
import Mistnet.Run
import Mistnet.Run.Types

-- | A snapshot: the request that starts its run, and the stop limit.
data SnapshotRequest = SnapshotRequest
  { snapshotRunRequest :: RunRequest
  , snapshotStopLimit :: Int
  -- ^ The snapshot ends after this many stops.
  }
  deriving (Eq, Show)

-- | A snapshot that ends after the first stop.
defaultSnapshot :: RunRequest -> SnapshotRequest
defaultSnapshot req = SnapshotRequest {snapshotRunRequest = req, snapshotStopLimit = 1}

data SnapshotResult = SnapshotResult
  { resultProjectRoot :: FilePath
  , resultBreakpoints :: [BreakpointStatus]
  , resultStops :: [Stop]
  , resultConditionErrors :: [Text]
  -- ^ Each distinct error from a breakpoint condition during the run.
  , resultOutput :: Text
  -- ^ What the program wrote to stdout and stderr.
  , resultEnd :: SnapshotEnd
  }
  deriving (Eq, Show)

-- | How a snapshot ended.
data SnapshotEnd
  = -- | The run ended: the program ended, or the run failed.
    RunEnded End
  | -- | mistnet ended the run after the last stop that was asked for.
    StopLimit
  | -- | No stop and no program end within the stop timeout.
    StopTimeout Seconds
  deriving (Eq, Show)

-- | mistnet could not load the project or run the program.
snapshotFailed :: SnapshotEnd -> Bool
snapshotFailed (RunEnded end) = runFailed end
snapshotFailed StopLimit = False
snapshotFailed (StopTimeout _) = False

-- | Run one snapshot: let the program go on from each stop, until the stop
-- limit. hdb stops at the end, also after an exception or a signal.
runSnapshot :: SnapshotRequest -> IO SnapshotResult
runSnapshot = runSnapshotWith hdbConnector

-- | 'runSnapshot' with another connector.
runSnapshotWith :: Connector -> SnapshotRequest -> IO SnapshotResult
runSnapshotWith connector req = withRun connector (snapshotRunRequest req) $ \run statuses first -> do
  (stops, end) <- collect run [] first
  output <- finishRun run
  errors <- newConditionErrors run
  pure (SnapshotResult (runRoot run) statuses stops errors output end)
  where
    collect run stops outcome = case outcome of
      OutcomeStop n stop
        | n >= snapshotStopLimit req -> pure (reverse (stop : stops), StopLimit)
        | otherwise -> stepRun run ResumeContinue >>= collect run (stop : stops)
      OutcomeLastStop _ stop end -> pure (reverse (stop : stops), RunEnded end)
      -- A snapshot has no later call to change the breakpoints, so start the program.
      OutcomeNotStarted -> stepRun run ResumeContinue >>= collect run stops
      -- The program still runs.
      OutcomeRunning seconds -> pure (reverse stops, StopTimeout seconds)
      OutcomeEnd end -> pure (reverse stops, RunEnded end)
