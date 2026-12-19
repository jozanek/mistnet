-- | The one-shot snapshot: run a program under hdb to its stops, collect
-- the stack, the local variables and the values of expressions at each
-- stop, and end the run.
module Mistnet.Snapshot
  ( SnapshotResult (..)
  , runSnapshot
  ) where

import Data.Text (Text)
import Mistnet.Run
import Mistnet.Run.Types

data SnapshotResult = SnapshotResult
  { resultProjectRoot :: FilePath
  , resultBreakpoints :: [BreakpointStatus]
  , resultStops :: [Stop]
  , resultOutput :: Text
  -- ^ What the program wrote to stdout and stderr.
  , resultEnd :: End
  }
  deriving (Eq, Show)

-- | Run one snapshot: let the program go on from each stop, until the stop
-- limit. hdb stops at the end, also after an exception or a signal.
runSnapshot :: SnapshotRequest -> IO SnapshotResult
runSnapshot req = withRun req $ \run statuses first -> do
  (stops, end) <- collect run [] first
  output <- finishRun run
  pure (SnapshotResult (runRoot run) statuses stops output end)
  where
    collect run stops outcome = case outcome of
      OutcomeStop n stop
        | n >= requestMaxStops req -> pure (reverse (stop : stops), EndStopLimit)
        | otherwise -> stepRun run ResumeContinue >>= collect run (stop : stops)
      -- The program still runs.
      OutcomeRunning seconds -> pure (reverse stops, EndTimeout seconds)
      OutcomeEnd end -> pure (reverse stops, end)
