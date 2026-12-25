{-# LANGUAGE OverloadedStrings #-}

module OptionsTests (optionsTests) where

import Data.Either (isLeft)
import Data.Text qualified as T
import Mistnet.Cli (Command (..), commandInfo)
import Mistnet.Options
import Mistnet.Run.Types
import Mistnet.Snapshot (SnapshotRequest (..))
import Options.Applicative (defaultPrefs, execParserPure, getParseResult)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

optionsTests :: TestTree
optionsTests =
  testGroup
    "Options"
    [ testCase "each flag of the CLI goes to its own option" $
        parsed
          [ "--project=the project"
          , "--entry=the entry"
          , "--arg=an argument"
          , "--break=a breakpoint"
          , "--break-on-error"
          , "--eval=an expression"
          , "--stops=2"
          , "--timeout=3"
          , "--load-timeout=4"
          , "--hdb=the hdb"
          , "--trace=the trace"
          ]
          @?= Just
            SnapshotOptions
              { snapshotRunOptions =
                  RunOptions
                    { optionsProject = Just "the project"
                    , optionsEntry = Just "the entry"
                    , optionsArgs = ["an argument"]
                    , optionsBreakpoints = ["a breakpoint"]
                    , optionsExceptions = UncaughtExceptions
                    , optionsExpressions = ["an expression"]
                    , optionsTimeout = Just 3
                    , optionsLoadTimeout = Just 4
                    , optionsHdb = Just "the hdb"
                    , optionsTrace = Just "the trace"
                    }
              , snapshotStops = Just 2
              }
    , testCase "the flag --break-on-exception stops at all exceptions" $
        fmap (optionsExceptions . snapshotRunOptions) (parsed ["--break-on-exception"]) @?= Just AllExceptions
    , testCase "without flags, the CLI gives the default options" $
        parsed [] @?= Just (SnapshotOptions defaultRunOptions Nothing)
    , testCase "the default entry file is app/Main.hs" $
        withProject ["app/Main.hs", "Main.hs"] $ \root -> do
          built <- buildRunRequest defaultRunOptions {optionsProject = Just root}
          fmap requestEntryFile built @?= Right "app/Main.hs"
    , testCase "without app/Main.hs, the default entry file is Main.hs" $
        withProject ["Main.hs"] $ \root -> do
          built <- buildRunRequest defaultRunOptions {optionsProject = Just root}
          fmap requestEntryFile built @?= Right "Main.hs"
    , testCase "no entry file is an error" $
        withProject [] $ \root -> do
          built <- buildRunRequest defaultRunOptions {optionsProject = Just root}
          assertBool (show (fmap requestEntryFile built)) (isLeft built)
    , testCase "a missing project folder is an error" $ do
        built <- buildRunRequest defaultRunOptions {optionsProject = Just "/nonexistent/project"}
        fmap requestEntryFile built @?= Left "the project folder does not exist: /nonexistent/project"
    , testCase "zero stops is an error" $
        withProject ["Main.hs"] $ \root -> do
          built <- buildSnapshotRequest (SnapshotOptions defaultRunOptions {optionsProject = Just root} (Just 0))
          fmap snapshotStopLimit built @?= Left "the number of stops must be 1 or more"
    , testCase "the defaults" $
        withProject ["Main.hs"] $ \root -> do
          built <- buildSnapshotRequest (SnapshotOptions defaultRunOptions {optionsProject = Just root} Nothing)
          case built of
            Right (SnapshotRequest req stops) -> do
              requestProjectRoot req @?= root
              stops @?= 1
              requestStopTimeout req @?= 60
              requestLoadTimeout req @?= 300
              requestExceptionStops req @?= NoExceptionStops
            Left problem -> assertFailure (T.unpack problem)
    ]

-- | The options that the CLI reads from the flags of @mistnet snapshot@.
parsed :: [String] -> Maybe SnapshotOptions
parsed flags = case getParseResult (execParserPure defaultPrefs commandInfo ("snapshot" : flags)) of
  Just (SnapshotCommand options) -> Just options
  _ -> Nothing

-- | A temporary project folder with the given empty files.
withProject :: [FilePath] -> (FilePath -> IO a) -> IO a
withProject files action =
  withSystemTempDirectory "mistnet-options" $ \root -> do
    mapM_ (\file -> createDirectoryIfMissing True (takeDirectory (root </> file)) >> writeFile (root </> file) "") files
    action root
