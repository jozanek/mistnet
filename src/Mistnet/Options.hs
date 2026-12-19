{-# LANGUAGE OverloadedStrings #-}

-- | The options of a snapshot and of a session start, and their check.
-- The CLI and the MCP server both use this module, so they accept the
-- same input and give the same error messages.
module Mistnet.Options
  ( Options (..)
  , defaultOptions
  , buildRunRequest
  , buildSnapshotRequest
  , parseBreakpointSpec
  ) where

import Control.Monad (filterM)
import Data.Char (isDigit, isSpace)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Run.Types
import Mistnet.Snapshot (SnapshotRequest (..), defaultSnapshot)
import System.Directory (doesDirectoryExist, doesFileExist, makeAbsolute)
import System.FilePath ((</>))

data Options = Options
  { optionsProject :: Maybe FilePath
  -- ^ The project folder. The default is the current folder.
  , optionsEntry :: Maybe FilePath
  -- ^ The file with @main@. The default is @app/Main.hs@, else @Main.hs@.
  , optionsArgs :: [Text]
  , optionsBreakpoints :: [Text]
  -- ^ In the form @FILE:LINE [skip N] [if CONDITION]@.
  , optionsExceptions :: ExceptionStops
  , optionsExpressions :: [Text]
  , optionsStops :: Maybe Int
  , optionsTimeout :: Maybe Int
  , optionsLoadTimeout :: Maybe Int
  , optionsHdb :: Maybe FilePath
  , optionsTrace :: Maybe FilePath
  }
  deriving (Eq, Show)

defaultOptions :: Options
defaultOptions =
  Options
    { optionsProject = Nothing
    , optionsEntry = Nothing
    , optionsArgs = []
    , optionsBreakpoints = []
    , optionsExceptions = NoExceptionStops
    , optionsExpressions = []
    , optionsStops = Nothing
    , optionsTimeout = Nothing
    , optionsLoadTimeout = Nothing
    , optionsHdb = Nothing
    , optionsTrace = Nothing
    }

-- | Check the options, and build the request that starts a run. 'Left' is
-- a message about wrong input. It ignores 'optionsStops': a session start
-- has no stop limit.
buildRunRequest :: Options -> IO (Either Text RunRequest)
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
buildSnapshotRequest :: Options -> IO (Either Text SnapshotRequest)
buildSnapshotRequest options = do
  built <- buildRunRequest options
  pure $ do
    defaults <- defaultSnapshot <$> built
    stops <- atLeastOne "the number of stops" (snapshotStopLimit defaults) (optionsStops options)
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

-- | Read a breakpoint in the form @FILE:LINE [skip N] [if CONDITION]@, for
-- example @src/Main.hs:12 skip 2 if n > 3@. FILE is relative to the project
-- folder, or an absolute path. "skip N" skips the first N hits. CONDITION
-- is a Haskell expression.
parseBreakpointSpec :: Text -> Either Text BreakpointSpec
parseBreakpointSpec text = do
  let (location, rest) = T.break isSpace (T.strip text)
  (file, line) <- parseLocation location
  (skip, afterSkip) <- parseSkip (T.strip rest)
  condition <- parseCondition afterSkip
  pure (BreakpointSpec (T.unpack file) line condition skip)
  where
    bad why =
      Left $
        "cannot read the breakpoint \""
          <> text
          <> "\": "
          <> why
          <> ". Use FILE:LINE [skip N] [if CONDITION], for example src/Main.hs:12 skip 2 if n > 3"
    parseLocation location =
      case T.breakOnEnd ":" location of
        (prefix, digits)
          | T.length prefix > 1
          , not (T.null digits)
          , T.all isDigit digits
          , n <- read (T.unpack digits)
          , n >= 1 ->
              Right (T.dropEnd 1 prefix, n)
        _ -> bad "it does not start with FILE:LINE"
    parseSkip rest =
      case T.stripPrefix "skip " rest of
        Nothing -> Right (Nothing, rest)
        Just afterWord ->
          let (digits, more) = T.span isDigit (T.stripStart afterWord)
           in if T.null digits
                then bad "skip needs a number"
                else Right (Just (read (T.unpack digits)), T.strip more)
    parseCondition rest
      | T.null rest = Right Nothing
      | Just condition <- T.stripPrefix "if " rest
      , not (T.null (T.strip condition)) =
          Right (Just (T.strip condition))
      | otherwise = bad ("\"" <> rest <> "\" is not skip N or if CONDITION")
