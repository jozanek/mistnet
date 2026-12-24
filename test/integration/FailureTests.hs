{-# LANGUAGE OverloadedStrings #-}

-- | Snapshots that cannot finish normally. mistnet must report them and
-- stop hdb.
module FailureTests (failureTests, sentDisconnect) where

import Data.ByteString qualified as BS
import Data.Text qualified as T
import GHC.Clock (getMonotonicTime)
import Mistnet.Render (renderSnapshot)
import Mistnet.Run.Types
import Mistnet.Snapshot
import System.Directory (makeAbsolute)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

failureTests :: TestTree
failureTests =
  testGroup
    "Failures"
    [ testCase "a project that does not compile" $
        withSystemTempDirectory "mistnet-test" $ \tmp -> do
          let trace = tmp </> "trace.jsonl"
          result <- snapshot "broken" (\r -> r {requestTraceFile = Just trace})
          let text = renderSnapshot result
          case resultEnd result of
            RunEnded (EndLoadFailed _) -> pure ()
            other -> assertFailure ("expected a load failure, got " ++ show other)
          assertBool ("no compiler error in:\n" ++ T.unpack text) $
            "app/Main.hs:4:18: error:" `T.isInfixOf` text && "No instance for" `T.isInfixOf` text
          assertBool ("color codes in:\n" ++ T.unpack text) (not ("\ESC" `T.isInfixOf` text))
          assertBool ("the list of GHC flags in:\n" ++ T.unpack text) (not ("libdir:" `T.isInfixOf` text))
          -- After a compile error, hdb does not answer disconnect, so the
          -- wait for the reply would only cost 2 s.
          sent <- sentDisconnect trace
          assertBool "mistnet sent disconnect after a failed load" (not sent)
    , testCase "a project that cabal cannot load" $ do
        result <- snapshot "nodep" id
        let text = renderSnapshot result
        case resultEnd result of
          RunEnded (EndLoadFailed _) -> pure ()
          other -> assertFailure ("expected a load failure, got " ++ show other)
        assertBool ("no cabal error in:\n" ++ T.unpack text) $
          "unknown package: no-such-package-xyz" `T.isInfixOf` text
        assertBool ("hdb's record in:\n" ++ T.unpack text) $
          not ("CradleError" `T.isInfixOf` text) && not ("cradleErrorStderr" `T.isInfixOf` text)
        assertBool ("the command line in:\n" ++ T.unpack text) (not ("Failed command:" `T.isInfixOf` text))
        assertBool ("a line about the program in:\n" ++ T.unpack text) (not ("Program output" `T.isInfixOf` text))
    , testCase "no stop within the stop timeout" $
        withSystemTempDirectory "mistnet-test" $ \tmp -> do
          let trace = tmp </> "trace.jsonl"
          start <- getMonotonicTime
          result <- snapshot "idle" (\r -> r {requestStopTimeout = 3, requestTraceFile = Just trace})
          end <- getMonotonicTime
          resultEnd result @?= StopTimeout 3
          resultOutput result @?= "waiting\n"
          -- About 5 s on a warm machine. The limit is higher, because a CI
          -- runner may load the project slowly. It still catches a hang.
          assertBool ("the snapshot took " ++ show (end - start) ++ " s") (end - start < 40)
          -- hdb does not answer disconnect while the program runs.
          sent <- sentDisconnect trace
          assertBool "mistnet sent disconnect while the program ran" (not sent)
    , testCase "a value that throws while hdb reads it ends the run" $ do
        -- hdb reads a String to its end, and its debugger thread dies when
        -- the String throws in the middle.
        result <- snapshot "counter" $ \r ->
          r {requestBreakpoints = [breakpointAt "app/Main.hs" 17], requestExpressions = ["\"ab\" ++ Prelude.undefined"]}
        length (resultStops result) @?= 1
        case resultEnd result of
          RunEnded (EndAborted message) ->
            assertBool ("no cause in:\n" ++ T.unpack message) ("Prelude.undefined" `T.isInfixOf` message)
          other -> assertFailure ("expected that hdb ended the debug session, got " ++ show other)
    , testCase "hdb is not found" $ do
        result <- snapshot "counter" (\r -> r {requestHdb = Just "/nonexistent/hdb"})
        resultEnd result @?= RunEnded (EndFailed (NoHdb (Just "/nonexistent/hdb")))
    , testCase "the entry file does not exist" $ do
        result <- snapshot "counter" (\r -> r {requestEntryFile = "app/Missing.hs"})
        -- cabal reports the missing file, so this is a failed load.
        case resultEnd result of
          RunEnded (EndLoadFailed _) -> pure ()
          other -> assertFailure ("expected a load failure, got " ++ show other)
        let text = renderSnapshot result
        assertBool ("the missing file is not in:\n" ++ T.unpack text) ("app/Missing.hs" `T.isInfixOf` text)
        assertBool ("hdb's record in:\n" ++ T.unpack text) (not ("CradleError" `T.isInfixOf` text))
    ]

snapshot :: FilePath -> (RunRequest -> RunRequest) -> IO SnapshotResult
snapshot program change = do
  root <- makeAbsolute ("test/integration/programs" </> program)
  runSnapshot (defaultSnapshot (change (defaultRequest root "app/Main.hs")))

-- | Did mistnet send a disconnect request? The file is a trace of the DAP
-- messages (@requestTraceFile@). The trace must show the launch request,
-- or the search would prove nothing.
sentDisconnect :: FilePath -> IO Bool
sentDisconnect trace = do
  bytes <- BS.readFile trace
  let sent command = ("\"command\":\"" <> command <> "\"") `BS.isInfixOf` bytes
  assertBool ("no launch request in " ++ trace) (sent "launch")
  pure (sent "disconnect")
