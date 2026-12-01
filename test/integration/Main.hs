module Main (main) where

import CliTests (cliTests)
import ClientTests (clientTests)
import FailureTests (failureTests)
import McpTests (mcpTests)
import SnapshotTests (snapshotTests)
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main = defaultMain (testGroup "integration" [clientTests, snapshotTests, failureTests, cliTests, mcpTests])
