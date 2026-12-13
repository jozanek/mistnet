module Main (main) where

import CliTests (cliTests)
import ClientTests (clientTests)
import FailureTests (failureTests)
import McpTests (mcpTests)
import MistnetProcess (runAsMistnetOr)
import SessionTests (sessionTests)
import SignalTests (signalTests)
import SnapshotTests (snapshotTests)
import Test.Tasty (defaultMain, testGroup)

-- | Run the tests. With a special first argument, run mistnet instead (see
-- "MistnetProcess").
main :: IO ()
main =
  runAsMistnetOr $
    defaultMain
      (testGroup "integration" [clientTests, snapshotTests, failureTests, cliTests, mcpTests, signalTests, sessionTests])
