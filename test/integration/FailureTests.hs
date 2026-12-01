{-# LANGUAGE OverloadedStrings #-}

-- | Snapshots that cannot finish normally. mistnet must report them and
-- stop hdb.
module FailureTests (failureTests) where

import Data.Text qualified as T
import GHC.Clock (getMonotonicTime)
import Mistnet.Render (renderSnapshot)
import Mistnet.Snapshot
import System.Directory (makeAbsolute)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

failureTests :: TestTree
failureTests =
  testGroup
    "Failures"
    [ testCase "a project that does not compile" $ do
        result <- snapshot "broken" id
        let text = renderSnapshot result
        case resultEnd result of
          EndLoadFailed _ -> pure ()
          other -> assertFailure ("expected a load failure, got " ++ show other)
        assertBool ("no compiler error in:\n" ++ T.unpack text) $
          "app/Main.hs:4:18: error:" `T.isInfixOf` text && "No instance for" `T.isInfixOf` text
        assertBool ("color codes in:\n" ++ T.unpack text) (not ("\ESC" `T.isInfixOf` text))
        assertBool ("the list of GHC flags in:\n" ++ T.unpack text) (not ("libdir:" `T.isInfixOf` text))
    , testCase "no stop within the stop timeout" $ do
        start <- getMonotonicTime
        result <- snapshot "idle" (\r -> r {requestStopTimeout = 3})
        end <- getMonotonicTime
        resultEnd result @?= EndTimeout 3
        resultOutput result @?= "waiting\n"
        -- About 5 s on a warm machine. The limit is higher, because a CI
        -- runner may load the project slowly. It still catches a hang.
        assertBool ("the snapshot took " ++ show (end - start) ++ " s") (end - start < 40)
    , testCase "hdb is not found" $ do
        result <- snapshot "counter" (\r -> r {requestHdb = Just "/nonexistent/hdb"})
        resultEnd result @?= EndFailed "cannot find hdb at /nonexistent/hdb"
    , testCase "the entry file does not exist" $ do
        result <- snapshot "counter" (\r -> r {requestEntryFile = "app/Missing.hs"})
        case resultEnd result of
          EndFailed _ -> pure ()
          other -> assertFailure ("expected a failure, got " ++ show other)
    ]

snapshot :: FilePath -> (SnapshotRequest -> SnapshotRequest) -> IO SnapshotResult
snapshot program change = do
  root <- makeAbsolute ("test/integration/programs" </> program)
  runSnapshot (change (defaultRequest root "app/Main.hs"))
