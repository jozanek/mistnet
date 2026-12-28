{-# LANGUAGE OverloadedStrings #-}

-- | Run snapshots on the small programs in test/integration/programs, and
-- compare the text with golden files. The program @outside@ uses the
-- package @outside-lib@, which is outside its project folder. Its tests
-- compare results, because the text has an absolute path.
module SnapshotTests (snapshotTests) where

import Control.Monad (unless)
import Data.ByteString.Lazy qualified as BL
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Mistnet.Render (renderSnapshot)
import Mistnet.Run.Types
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
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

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
    , goldenStops "counter-two-stops" "counter" 2 $ \r ->
        r
          { requestBreakpoints = [breakpointAt "app/Main.hs" 17]
          , requestExpressions = ["itemName item"]
          }
    , golden "counter-to-the-end" "counter" id
    , golden "counter-line-without-code" "counter" $ \r ->
        r {requestBreakpoints = [breakpointAt "app/Main.hs" 2]}
    , -- Line 12 has three places to stop. Line 11 has dead code, so hdb gives
      -- no reply for it. Line 40 is past the end of the file.
      golden "bindings-breakpoints" "bindings" $ \r ->
        r {requestBreakpoints = [breakpointAt "app/Main.hs" line | line <- [12, 5, 11, 40]]}
    , -- hdb 0.15.0.0 does not support a hit count together with a condition.
      golden "bindings-skip-and-condition" "bindings" $ \r ->
        r
          { requestBreakpoints =
              [ (breakpointAt "app/Main.hs" 12) {breakpointSkip = Just 1, breakpointCondition = Just "r > 1"}
              , breakpointAt "app/Main.hs" 5
              ]
          }
    , testCase "a line with dead code next to live code" $ do
        root <- makeAbsolute ("test/integration/programs" </> "bindings")
        let answersFor lines' = do
              let req = (defaultRequest root "app/Main.hs") {requestBreakpoints = map (breakpointAt "app/Main.hs") lines'}
              map statusAnswer . resultBreakpoints <$> runSnapshot (defaultSnapshot req)
        -- Line 5 comes twice, so the second breakpoint replaces the first.
        between <- answersFor [5, 11, 5]
        between @?= [Replaced (breakpointAt "app/Main.hs" 5), NoAnswer, Verified (Just 5)]
        -- On line 15, hdb finds only the dead binding. Line 16 is in an
        -- expression that starts on line 15.
        oneStartLine <- answersFor [16, 5, 15]
        oneStartLine @?= [Verified (Just 15), Verified (Just 5), NoAnswer]
    , testCase "a file outside the project folder, written in two ways, gets no hint when hdb knows it" $ do
        root <- makeAbsolute ("test/integration/programs" </> "outside")
        lib <- makeAbsolute ("test/integration/programs" </> "outside-lib/src/Lib.hs")
        let req =
              (defaultRequest root "app/Main.hs")
                { requestBreakpoints = [breakpointAt lib 4, breakpointAt "../outside-lib/src/Lib.hs" 2]
                }
        result <- runSnapshot (defaultSnapshot req)
        map statusAnswer (resultBreakpoints result) @?= [Verified (Just 4), CannotStop Nothing]
    , testCase "a dead-code line in a package outside the project folder gets no advice about its path" $ do
        root <- makeAbsolute ("test/integration/programs" </> "outside")
        lib <- makeAbsolute ("test/integration/programs" </> "outside-lib/src/Lib.hs")
        let answersFor file = do
              let req = (defaultRequest root "app/Main.hs") {requestBreakpoints = [breakpointAt file 6]}
              map statusAnswer . resultBreakpoints <$> runSnapshot (defaultSnapshot req)
        absolute <- answersFor lib
        absolute @?= [NoAnswer]
        relative <- answersFor "../outside-lib/src/Lib.hs"
        relative @?= [NoAnswer]
    , -- The two conditions are on one line, so only the second breakpoint
      -- stops the program: once, at cheese.
      goldenStops "counter-replaced" "counter" 5 $ \r ->
        r
          { requestBreakpoints =
              [ (breakpointAt "app/Main.hs" 17) {breakpointCondition = Just ("itemPrice item == " <> price)}
              | price <- ["3", "7"]
              ]
          , requestExpressions = ["itemName item"]
          }
    , testCase "a later breakpoint replaces an earlier one only at the same place" $ do
        root <- makeAbsolute ("test/integration/programs" </> "places")
        let specs = map (breakpointAt "app/Main.hs") [10, 11, 12, 15, 16]
            req = (defaultRequest root "app/Main.hs") {requestBreakpoints = specs}
        result <- runSnapshot (SnapshotRequest req 8)
        -- Lines 10 to 12 are one expression. Lines 15 and 16 give two
        -- expressions with one start and two ends.
        let line12 = breakpointAt "app/Main.hs" 12
        map statusAnswer (resultBreakpoints result)
          @?= [Replaced line12, Replaced line12, Verified (Just 10), Verified (Just 15), Verified (Just 15)]
        [frameLine frame | Stop {stopFrames = frame : _} <- resultStops result] @?= [10, 15, 15]
    , testCase "an expression that fails with an unknown runtime type gets a note" $ do
        root <- makeAbsolute ("test/integration/programs" </> "places")
        let req =
              (defaultRequest root "app/Main.hs")
                { requestBreakpoints = [breakpointAt "app/Main.hs" 23]
                , requestExpressions = ["show xs", "xs == ([1] :: [Int])"]
                }
        text <- renderSnapshot <$> runSnapshot (defaultSnapshot req)
        assertBool (T.unpack text) ("Cannot resolve unknown runtime type" `T.isInfixOf` text)
        assertBool (T.unpack text) ("is an interactive-debugger skolem" `T.isInfixOf` text)
        assertBool (T.unpack text) $
          "\nNote: GHC does not know a type that an expression needs." `T.isInfixOf` text
    , testCase "failed breakpoint conditions show each distinct error once" $ do
        root <- makeAbsolute ("test/integration/programs" </> "counter")
        let req =
              (defaultRequest root "app/Main.hs")
                { requestBreakpoints =
                    [ (breakpointAt "app/Main.hs" 8) {breakpointCondition = Just "nope == 1"}
                    , (breakpointAt "app/Main.hs" 16) {breakpointCondition = Just "(error \"bad\" :: Bool)"}
                    , (breakpointAt "app/Main.hs" 17) {breakpointCondition = Just "doubled"}
                    ]
                }
        text <- renderSnapshot <$> runSnapshot (defaultSnapshot req)
        assertBool (T.unpack text) ("Breakpoint condition errors:\n" `T.isInfixOf` text)
        assertBool (T.unpack text) ("Variable not in scope: nope" `T.isInfixOf` text)
        length (T.breakOnAll "\"expression resultType is != Bool\"" text) @?= 1
        length (T.breakOnAll "HasCallStack backtrace:" text) @?= 1
    , testCase "a very long value is cut after 2,000 characters, and the hint continues where the cut ended" $ do
        root <- makeAbsolute ("test/integration/programs" </> "counter")
        let expr = "unlines (map show [1000 .. 1999 :: Int])"
            nextPart = "take 500 (drop 2000 (show (" <> expr <> ")))"
            req =
              (defaultRequest root "app/Main.hs")
                { requestBreakpoints = [breakpointAt "app/Main.hs" 17]
                , requestExpressions = [expr, nextPart]
                }
        text <- renderSnapshot <$> runSnapshot (defaultSnapshot req)
        assertBool (T.unpack text) $
          "1332\\n1\n      (cut: 2,000 of 6,002 characters. Ask for a part, for example take 500 (drop 2000 (show (EXPR))).)"
            `T.isInfixOf` text
        assertBool (T.unpack text) ("= \"333\\\\n1334" `T.isInfixOf` text)
    , golden "thunk-throws" "thunk" $ \r ->
        r {requestBreakpoints = [breakpointAt "app/Main.hs" 7], requestExpressions = ["x", "1 + 1"]}
    , golden "crash-uncaught-stop" "crash" $ \r ->
        r {requestExceptionStops = UncaughtExceptions, requestExpressions = ["_exception"]}
    , golden "crash-no-stop" "crash" id
    , testCase "a project folder with .. in its path" $ do
        root <- makeAbsolute ("test/integration/programs" </> "crash" </> ".." </> "counter")
        let req = (defaultRequest root "app/Main.hs") {requestBreakpoints = [breakpointAt "app/Main.hs" 17]}
        result <- runSnapshot (defaultSnapshot req)
        map statusVerified (resultBreakpoints result) @?= [True]
    , testCase "a project folder and a breakpoint file behind a symbolic link" $ do
        programs <- makeAbsolute "test/integration/programs"
        link <- makeAbsolute "dist-newstyle/test-programs/link"
        createDirectoryIfMissing True "dist-newstyle/test-programs"
        linked <- doesPathExist link
        unless linked (createDirectoryLink programs link)
        result <-
          runSnapshot $
            defaultSnapshot
              (defaultRequest (link </> "outside") "app/Main.hs")
                { requestBreakpoints = [breakpointAt "app/Main.hs" 6, breakpointAt (link </> "outside-lib/src/Lib.hs") 4]
                }
        map statusVerified (resultBreakpoints result) @?= [True, True]
    , testCase "a relative and an absolute path to one file keep all breakpoints" $ do
        root <- makeAbsolute ("test/integration/programs" </> "counter")
        let req =
              (defaultRequest root "app/Main.hs")
                { requestBreakpoints = [breakpointAt "app/Main.hs" 7, breakpointAt (root </> "app/Main.hs") 17]
                }
        result <- runSnapshot (SnapshotRequest req 4)
        map statusVerified (resultBreakpoints result) @?= [True, True]
        [frameLine frame | Stop {stopFrames = frame : _} <- resultStops result] @?= [7, 17, 17, 17]
    , testCase "an absolute path outside the project folder works like the path with .." $ do
        root <- makeAbsolute ("test/integration/programs" </> "outside")
        lib <- makeAbsolute ("test/integration/programs" </> "outside-lib/src/Lib.hs")
        let run file =
              runSnapshot $
                defaultSnapshot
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
          runSnapshot $
            defaultSnapshot
              (defaultRequest root "app/Main.hs")
                { requestBreakpoints = [breakpointAt (programs </> "outside-lib/src/Lib.hs") 4]
                }
        map statusVerified (resultBreakpoints result) @?= [True]
    ]

-- | A golden test of a snapshot that ends after the first stop.
golden :: String -> FilePath -> (RunRequest -> RunRequest) -> TestTree
golden name program = goldenStops name program 1

-- | A golden test of a snapshot that ends after this many stops.
goldenStops :: String -> FilePath -> Int -> (RunRequest -> RunRequest) -> TestTree
goldenStops name program stops change =
  goldenVsString name ("test/integration/golden" </> name <> ".txt") $ do
    root <- makeAbsolute ("test/integration/programs" </> program)
    result <- runSnapshot (SnapshotRequest (change (defaultRequest root "app/Main.hs")) stops)
    pure (BL.fromStrict (TE.encodeUtf8 (renderSnapshot result)))
