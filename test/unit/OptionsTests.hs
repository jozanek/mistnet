{-# LANGUAGE OverloadedStrings #-}

module OptionsTests (optionsTests) where

import Data.Either (isLeft)
import Data.Text qualified as T
import Mistnet.Options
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
    [ testCase "the default entry file is app/Main.hs" $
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
