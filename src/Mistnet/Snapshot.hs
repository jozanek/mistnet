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

import Data.Maybe (listToMaybe)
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
  , resultOutput :: Text
  -- ^ What the program wrote to stdout and stderr.
  , resultEnd :: SnapshotEnd
  }
  deriving (Eq, Show)

-- | How a snapshot ended.
data SnapshotEnd
  = -- | The run ended: the program finished, or the run failed.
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
  pure (SnapshotResult (runRoot run) statuses stops output end)
  where
    collect run stops outcome = case outcome of
      OutcomeStop n stop
        | n >= snapshotStopLimit req -> pure (reverse (stop : stops), maybe StopLimit RunEnded (closedAt stop))
        | otherwise -> stepRun run ResumeContinue >>= collect run (stop : stops)
      -- The program still runs.
      OutcomeRunning seconds -> pure (reverse stops, StopTimeout seconds)
      OutcomeEnd end -> pure (reverse stops, RunEnded end)

-- | The end of a run when the connection closed while mistnet looked at
-- the stop. Then the run failed, also at the stop limit: the stop does not
-- have all its data.
closedAt :: Stop -> Maybe End
closedAt stop = listToMaybe [EndFailed failure | failure@(ClientFailure (Closed _)) <- failures]
  where
    failures = stopProblems stop ++ [failure | (_, CouldNotEvaluate failure) <- stopValues stop]
