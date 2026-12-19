{-# LANGUAGE OverloadedStrings #-}

module OptionsTests (optionsTests) where

import Data.Either (isLeft)
import Data.Text qualified as T
import Mistnet.Options
import Mistnet.Render (renderBreakpointSpec)
import Mistnet.Run.Types
import Mistnet.Snapshot (SnapshotRequest (..))
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

optionsTests :: TestTree
optionsTests =
  testGroup
    "Options"
    [ testCase "a plain breakpoint" $
        parseBreakpointSpec "src/Main.hs:12" @?= Right (breakpointAt "src/Main.hs" 12)
    , testCase "a breakpoint with skip and condition" $
        parseBreakpointSpec "  src/Main.hs:12 skip 2 if n > 3 && even n "
          @?= Right (BreakpointSpec "src/Main.hs" 12 (Just "n > 3 && even n") (Just 2))
    , testCase "a condition with a colon" $
        parseBreakpointSpec "app/Main.hs:25 if name x == \"a:b\""
          @?= Right (BreakpointSpec "app/Main.hs" 25 (Just "name x == \"a:b\"") Nothing)
    , testCase "the text of a breakpoint reads back" $ do
        let spec = BreakpointSpec "src/X.hs" 7 (Just "x > 1") (Just 4)
        parseBreakpointSpec (renderBreakpointSpec spec) @?= Right spec
    , testCase "wrong breakpoints" $
        mapM_
          (\text -> assertBool (show text) (isLeft (parseBreakpointSpec text)))
          [ "src/Main.hs"
          , "src/Main.hs:"
          , "src/Main.hs:0"
          , "src/Main.hs:x"
          , ":12"
          , "src/Main.hs:12 skip"
          , "src/Main.hs:12 skip x"
          , "src/Main.hs:12 if"
          , "src/Main.hs:12 when x"
          ]
    , testCase "the default entry file is app/Main.hs" $
        withProject ["app/Main.hs", "Main.hs"] $ \root -> do
          built <- buildRunRequest defaultOptions {optionsProject = Just root}
          fmap requestEntryFile built @?= Right "app/Main.hs"
    , testCase "without app/Main.hs, the default entry file is Main.hs" $
        withProject ["Main.hs"] $ \root -> do
          built <- buildRunRequest defaultOptions {optionsProject = Just root}
          fmap requestEntryFile built @?= Right "Main.hs"
    , testCase "no entry file is an error" $
        withProject [] $ \root -> do
          built <- buildRunRequest defaultOptions {optionsProject = Just root}
          assertBool (show (fmap requestEntryFile built)) (isLeft built)
    , testCase "a missing project folder is an error" $ do
        built <- buildRunRequest defaultOptions {optionsProject = Just "/nonexistent/project"}
        fmap requestEntryFile built @?= Left "the project folder does not exist: /nonexistent/project"
    , testCase "zero stops is an error" $
        withProject ["Main.hs"] $ \root -> do
          built <- buildSnapshotRequest defaultOptions {optionsProject = Just root, optionsStops = Just 0}
          fmap snapshotStopLimit built @?= Left "the number of stops must be 1 or more"
    , testCase "the defaults" $
        withProject ["Main.hs"] $ \root -> do
          built <- buildSnapshotRequest defaultOptions {optionsProject = Just root}
          case built of
            Right (SnapshotRequest req stops) -> do
              requestProjectRoot req @?= root
              stops @?= 1
              requestStopTimeout req @?= 60
              requestLoadTimeout req @?= 300
              requestExceptionStops req @?= NoExceptionStops
            Left problem -> assertFailure (T.unpack problem)
    ]

-- | A temporary project folder with the given empty files.
withProject :: [FilePath] -> (FilePath -> IO a) -> IO a
withProject files action =
  withSystemTempDirectory "mistnet-options" $ \root -> do
    mapM_ (\file -> createDirectoryIfMissing True (takeDirectory (root </> file)) >> writeFile (root </> file) "") files
    action root
