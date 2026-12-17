{-# LANGUAGE OverloadedStrings #-}

-- | Run snapshots on the small programs in test/integration/programs, and
-- compare the text with golden files. The program @outside@ uses the
-- package @outside-lib@, which is outside its project folder. Its tests
-- compare results, because the text has an absolute path.
module SnapshotTests (snapshotTests) where

import Control.Monad (unless)
import Data.ByteString.Lazy qualified as BL
import Data.Text.Encoding qualified as TE
import Mistnet.Render (renderSnapshot)
import Mistnet.Snapshot
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , createDirectoryLink
  , doesPathExist
  , makeAbsolute
  )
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
    , testCase "a project folder with .. in its path" $ do
        root <- makeAbsolute ("test/integration/programs" </> "crash" </> ".." </> "counter")
        result <- runSnapshot (defaultRequest root "app/Main.hs") {requestBreakpoints = [breakpointAt "app/Main.hs" 17]}
        map statusVerified (resultBreakpoints result) @?= [True]
    , testCase "a project folder and a breakpoint file behind a symbolic link" $ do
        programs <- makeAbsolute "test/integration/programs"
        link <- makeAbsolute "dist-newstyle/test-programs/link"
        createDirectoryIfMissing True "dist-newstyle/test-programs"
        linked <- doesPathExist link
        unless linked (createDirectoryLink programs link)
        result <-
          runSnapshot
            (defaultRequest (link </> "outside") "app/Main.hs")
              { requestBreakpoints = [breakpointAt "app/Main.hs" 6, breakpointAt (link </> "outside-lib/src/Lib.hs") 4]
              }
        map statusVerified (resultBreakpoints result) @?= [True, True]
    , testCase "a relative and an absolute path to one file keep all breakpoints" $ do
        root <- makeAbsolute ("test/integration/programs" </> "counter")
        let run files =
              runSnapshot
                (defaultRequest root "app/Main.hs")
                  { requestBreakpoints = zipWith breakpointAt files [7, 17]
                  , requestMaxStops = 4
                  }
        same <- run ["app/Main.hs", "app/Main.hs"]
        mixed <- run ["app/Main.hs", root </> "app/Main.hs"]
        length (resultStops same) @?= 4
        map statusVerified (resultBreakpoints mixed) @?= [True, True]
        resultStops mixed @?= resultStops same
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
    , testCase "an absolute path works when cabal.project names the package by its absolute path" $ do
        programs <- makeAbsolute "test/integration/programs"
        -- cabal.project needs the absolute path of this checkout, so the
        -- test writes the project. The folder is the same in each run:
        -- hie-bios keeps a cache for each project path.
        root <- makeAbsolute "dist-newstyle/test-programs/outside-absolute"
        createDirectoryIfMissing True (root </> "app")
        copyFile (programs </> "outside/outside.cabal") (root </> "outside.cabal")
        copyFile (programs </> "outside/app/Main.hs") (root </> "app/Main.hs")
        writeFile
          (root </> "cabal.project")
          ("packages: . " ++ (programs </> "outside-lib") ++ "\nwith-compiler: ghc-9.14.1\n")
        result <-
          runSnapshot
            (defaultRequest root "app/Main.hs")
              { requestBreakpoints = [breakpointAt (programs </> "outside-lib/src/Lib.hs") 4]
              }
        map statusVerified (resultBreakpoints result) @?= [True]
    ]

golden :: String -> FilePath -> (SnapshotRequest -> SnapshotRequest) -> TestTree
golden name program change =
  goldenVsString name ("test/integration/golden" </> name <> ".txt") $ do
    root <- makeAbsolute ("test/integration/programs" </> program)
    result <- runSnapshot (change (defaultRequest root "app/Main.hs"))
    pure (BL.fromStrict (TE.encodeUtf8 (renderSnapshot result)))
