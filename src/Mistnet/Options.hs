{-# LANGUAGE OverloadedStrings #-}

-- | The options of a snapshot and of a session start, and their check.
-- The CLI and the MCP server both use this module, so they accept the
-- same input and give the same error messages.
module Mistnet.Options
  ( RunOptions (..)
  , defaultRunOptions
  , SnapshotOptions (..)
  , buildRunRequest
  , buildSnapshotRequest
  ) where

import Control.Monad (filterM)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Breakpoints (parseBreakpointSpec)
import Mistnet.Run.Types
import Mistnet.Snapshot (SnapshotRequest (..), defaultSnapshot)
import System.Directory (doesDirectoryExist, doesFileExist, makeAbsolute)
import System.FilePath ((</>))

-- | The options that start a run. A session start has only these. The fields
-- are strict, so that a 'RunOptions' without one of them does not compile.
data RunOptions = RunOptions
  { optionsProject :: !(Maybe FilePath)
  -- ^ The project folder. The default is the current folder.
  , optionsEntry :: !(Maybe FilePath)
  -- ^ The file with @main@. The default is @app/Main.hs@, else @Main.hs@.
  , optionsArgs :: ![Text]
  , optionsBreakpoints :: ![Text]
  -- ^ In the form @FILE:LINE [skip N] [if CONDITION]@.
  , optionsExceptions :: !ExceptionStops
  , optionsExpressions :: ![Text]
  , optionsTimeout :: !(Maybe Int)
  , optionsLoadTimeout :: !(Maybe Int)
  , optionsHdb :: !(Maybe FilePath)
  , optionsTrace :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

-- | The options of a snapshot: the options that start its run, and the stop
-- limit.
data SnapshotOptions = SnapshotOptions
  { snapshotRunOptions :: !RunOptions
  , snapshotStops :: !(Maybe Int)
  -- ^ The default is 1.
  }
  deriving (Eq, Show)

defaultRunOptions :: RunOptions
defaultRunOptions =
  RunOptions
    { optionsProject = Nothing
    , optionsEntry = Nothing
    , optionsArgs = []
    , optionsBreakpoints = []
    , optionsExceptions = NoExceptionStops
    , optionsExpressions = []
    , optionsTimeout = Nothing
    , optionsLoadTimeout = Nothing
    , optionsHdb = Nothing
    , optionsTrace = Nothing
    }

-- | Check the options, and build the request that starts a run. 'Left' is
-- a message about wrong input.
buildRunRequest :: RunOptions -> IO (Either Text RunRequest)
buildRunRequest options = do
  root <- makeAbsolute (fromMaybe "." (optionsProject options))
  rootExists <- doesDirectoryExist root
  if not rootExists
    then pure (Left ("the project folder does not exist: " <> T.pack root))
    else do
      entry <- findEntry root (optionsEntry options)
      pure $ do
        entryFile <- entry
        let defaults = defaultRequest root entryFile
        specs <- traverse parseBreakpointSpec (optionsBreakpoints options)
        stopTimeout <- atLeastOne "the timeout" (requestStopTimeout defaults) (optionsTimeout options)
        loadTimeout <- atLeastOne "the load timeout" (requestLoadTimeout defaults) (optionsLoadTimeout options)
        pure
          defaults
            { requestArgs = optionsArgs options
            , requestBreakpoints = specs
            , requestExceptionStops = optionsExceptions options
            , requestExpressions = optionsExpressions options
            , requestStopTimeout = stopTimeout
            , requestLoadTimeout = loadTimeout
            , requestHdb = optionsHdb options
            , requestTraceFile = optionsTrace options
            }

-- | Check the options, and build the request of a snapshot: the request
-- that starts the run, and the stop limit.
buildSnapshotRequest :: SnapshotOptions -> IO (Either Text SnapshotRequest)
buildSnapshotRequest options = do
  built <- buildRunRequest (snapshotRunOptions options)
  pure $ do
    defaults <- defaultSnapshot <$> built
    stops <- atLeastOne "the number of stops" (snapshotStopLimit defaults) (snapshotStops options)
    pure defaults {snapshotStopLimit = stops}

findEntry :: FilePath -> Maybe FilePath -> IO (Either Text FilePath)
findEntry root (Just entry) = do
  exists <- doesFileExist (root </> entry)
  pure $
    if exists
      then Right entry
      else Left ("the entry file does not exist: " <> T.pack entry)
findEntry root Nothing = do
  found <- filterM (doesFileExist . (root </>)) ["app/Main.hs", "Main.hs"]
  pure $ case found of
    entry : _ -> Right entry
    [] -> Left "the project folder has no app/Main.hs and no Main.hs. Give the entry file."

atLeastOne :: Text -> Int -> Maybe Int -> Either Text Int
atLeastOne _ fallback Nothing = Right fallback
atLeastOne name _ (Just n)
  | n >= 1 = Right n
  | otherwise = Left (name <> " must be 1 or more")
