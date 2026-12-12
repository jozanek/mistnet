{-# LANGUAGE OverloadedStrings #-}

-- | Run snapshots on the small programs in test/integration/programs, and
-- compare the text with golden files. The program @outside@ uses the
-- package @outside-lib@, which is outside its project folder.
module SnapshotTests (snapshotTests) where

import Data.ByteString.Lazy qualified as BL
import Data.Text.Encoding qualified as TE
import Mistnet.Render (renderSnapshot)
import Mistnet.Snapshot
import System.Directory (makeAbsolute)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit (testCase, (@?=))

snapshotTests :: TestTree
snapshotTests =
  testGroup
    "Snapshot"
    [ golden "counter-breakpoint" "counter" $ \r ->
        r {requestBreakpoints = [breakpointAt "app/Main.hs" 17], requestExpressions = ["itemName item", "doubled"]}
    , golden "counter-condition" "counter" $ \r ->
        r
          { requestBreakpoints = [(breakpointAt "app/Main.hs" 17) {breakpointCondition = Just "itemName item == \"cheese\""}]
          , requestExpressions = ["itemName item"]
          }
    , golden "counter-skip" "counter" $ \r ->
        r
          { requestBreakpoints = [(breakpointAt "app/Main.hs" 17) {breakpointSkip = Just 1}]
          , requestExpressions = ["itemName item"]
          }
    , golden "counter-two-stops" "counter" $ \r ->
        r
          { requestBreakpoints = [breakpointAt "app/Main.hs" 17]
          , requestExpressions = ["itemName item"]
          , requestMaxStops = 2
          }
    , golden "counter-to-the-end" "counter" id
    , golden "counter-line-without-code" "counter" $ \r ->
        r {requestBreakpoints = [breakpointAt "app/Main.hs" 2]}
    , golden "thunk-throws" "thunk" $ \r ->
        r {requestBreakpoints = [breakpointAt "app/Main.hs" 7], requestExpressions = ["x", "1 + 1"]}
    , golden "crash-uncaught-stop" "crash" $ \r -> r {requestExceptionStops = UncaughtExceptions}
    , golden "crash-no-stop" "crash" id
    , golden "outside-library" "outside" $ \r ->
        r {requestBreakpoints = [breakpointAt "../outside-lib/src/Lib.hs" 4], requestExpressions = ["n"]}
    , testCase "an absolute path outside the project folder works like the path with .." $ do
        root <- makeAbsolute ("test/integration/programs" </> "outside")
        lib <- makeAbsolute ("test/integration/programs" </> "outside-lib/src/Lib.hs")
        let run file =
              runSnapshot
                (defaultRequest root "app/Main.hs")
                  { requestBreakpoints = [breakpointAt file 4]
                  , requestExpressions = ["n"]
                  }
        relative <- run "../outside-lib/src/Lib.hs"
        absolute <- run lib
        map statusVerified (resultBreakpoints absolute) @?= [True]
        resultStops absolute @?= resultStops relative
        resultEnd absolute @?= resultEnd relative
    ]

golden :: String -> FilePath -> (SnapshotRequest -> SnapshotRequest) -> TestTree
golden name program change =
  goldenVsString name ("test/integration/golden" </> name <> ".txt") $ do
    root <- makeAbsolute ("test/integration/programs" </> program)
    result <- runSnapshot (change (defaultRequest root "app/Main.hs"))
    pure (BL.fromStrict (TE.encodeUtf8 (renderSnapshot result)))
