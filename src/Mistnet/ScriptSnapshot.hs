{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The snapshot through an hdb script, not through DAP. Experimental: it
-- needs an hdb with the script API (newer than 0.15.0.0).
--
-- mistnet starts @hdb cli@ and loads the script @script/MistnetSnapshot.hs@
-- into it. The script sets the breakpoints, runs the program and writes
-- what it sees at each stop to an events file, one JSON object per line.
-- mistnet reads the events and builds the same 'SnapshotResult' as the DAP
-- snapshot, so the text is the same.
module Mistnet.ScriptSnapshot
  ( runScriptSnapshot
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (when)
import Data.Aeson (FromJSON (..), Value, eitherDecodeStrict, withObject, (.:), (.:?))
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.List (find, stripPrefix)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import GHC.Clock (getMonotonicTime)
import Language.Haskell.TH.Syntax (addDependentFile, lift, runIO)
import Mistnet.Hdb
import Mistnet.Signals (stopOnSignal)
import Mistnet.Snapshot
import System.FilePath ((</>))
import System.IO (hClose, hPutStr)
import System.IO.Temp (withSystemTempDirectory)

-- | The source of @script/MistnetSnapshot.hs@, read at compile time.
scriptSource :: String
scriptSource =
  $( do
       let path = "script/MistnetSnapshot.hs"
       addDependentFile path
       runIO (readFile path) >>= lift
   )

-- | Run one snapshot through an hdb script. hdb stops at the end, also
-- after an exception or a signal.
runScriptSnapshot :: SnapshotRequest -> IO SnapshotResult
runScriptSnapshot req = stopOnSignal $ do
  found <- findHdb (requestHdb req)
  case found of
    Left problem -> pure (emptyResult (EndFailed problem))
    Right hdb ->
      withSystemTempDirectory "mistnet" $ \tmp -> do
        let scriptFile = tmp </> "MistnetSnapshot.hs"
            eventsFile = tmp </> "events.jsonl"
            logFile = tmp </> "hdb.log"
        writeFile scriptFile scriptSource
        writeFile eventsFile ""
        bracket
          (startHdbCli hdb (requestProjectRoot req) (requestEntryFile req) ["-fdiagnostics-color=never"] logFile)
          (stopHdb . fst)
          $ \(p, commands) -> do
            hPutStr commands (scriptCommands req scriptFile eventsFile)
            hClose commands
            (events, waited) <- waitForEnd p req eventsFile
            -- Give hdb a moment to write the last program output and exit.
            waitForExit p
            hdbOutput <- TIO.readFile logFile
            pure (buildResult req events waited hdbOutput)
  where
    emptyResult = SnapshotResult (requestProjectRoot req) [] [] ""

-- | The lines for @hdb cli@: load the script, run it, and exit.
scriptCommands :: SnapshotRequest -> FilePath -> FilePath -> String
scriptCommands req scriptFile eventsFile =
  unlines
    [ "load " ++ show scriptFile
    , unwords
        [ "mistnetSnapshot"
        , show eventsFile
        , show [(breakpointFile s, breakpointLine s, breakpointSkip s, T.unpack <$> breakpointCondition s) | s <- requestBreakpoints req]
        , show exceptionCode
        , show (map T.unpack (requestExpressions req))
        , show (requestMaxStops req)
        , show (map T.unpack (requestArgs req))
        ]
    , "exit"
    ]
  where
    exceptionCode :: Int
    exceptionCode = case requestExceptionStops req of
      NoExceptionStops -> 0
      UncaughtExceptions -> 1
      AllExceptions -> 2

-- | How the wait for the events ended.
data Waited
  = -- | The script wrote its end event.
    GotEnd
  | -- | hdb exited before the end event.
    HdbExited
  | -- | No new event within the timeout. 'True' if the script had started.
    TimedOutWaiting Bool

-- | Wait until the script writes its end event, or hdb exits, or a timeout
-- ends. Until the script starts, the timeout is the load timeout. After
-- that, it is the stop timeout, counted from the last event.
waitForEnd :: HdbProcess -> SnapshotRequest -> FilePath -> IO ([Value], Waited)
waitForEnd p req eventsFile = do
  start <- getMonotonicTime
  loop 0 start
  where
    loop :: Int -> Double -> IO ([Value], Waited)
    loop seen since = do
      events <- readEvents eventsFile
      now <- getMonotonicTime
      running <- hdbRunning p
      let count = length events
          since' = if count > seen then now else since
          started = count > 0
          limit = fromIntegral (if started then requestStopTimeout req else requestLoadTimeout req)
      if
        | any isEnd events -> pure (events, GotEnd)
        | not running -> (,HdbExited) <$> readEvents eventsFile
        | now - since' > limit -> pure (events, TimedOutWaiting started)
        | otherwise -> threadDelay 100000 >> loop count since'
    isEnd event = eventKind event == Just "end"

-- | The complete lines of the events file, decoded.
readEvents :: FilePath -> IO [Value]
readEvents eventsFile = do
  content <- BS.readFile eventsFile
  -- The script may be in the middle of a line.
  let complete = BC.dropWhileEnd (/= '\n') content
  pure (mapMaybe (either (const Nothing) Just . eitherDecodeStrict) (BC.lines complete))

-- | Wait at most 2 seconds for hdb to exit.
waitForExit :: HdbProcess -> IO ()
waitForExit p = go (20 :: Int)
  where
    go 0 = pure ()
    go n = do
      running <- hdbRunning p
      when running $ threadDelay 100000 >> go (n - 1)

eventKind :: Value -> Maybe Text
eventKind = either (const Nothing) Just . parseEither (withObject "event" (.: "event"))

buildResult :: SnapshotRequest -> [Value] -> Waited -> Text -> SnapshotResult
buildResult req events waited hdbOutput =
  SnapshotResult
    { resultProjectRoot = requestProjectRoot req
    , resultBreakpoints = zipWith status [0 :: Int ..] (requestBreakpoints req)
    , resultStops = mapMaybe decodeStop events
    , resultOutput = programOutput <> uncaught
    , resultEnd = end
    }
  where
    programOutput = cleanOutput hdbOutput
    eventsOf name = [e | e <- events, eventKind e == Just name]
    started = not (null (eventsOf "ready"))

    status i spec =
      case find ((== Just i) . field "index") (eventsOf "breakpoint") of
        Just e ->
          BreakpointStatus spec (fromMaybe False (field "verified" e)) (field "line" e) Nothing
        Nothing -> BreakpointStatus spec False Nothing (Just "hdb sent no answer for this breakpoint")

    endEvent = case eventsOf "end" of
      e : _ -> Just e
      [] -> Nothing

    -- hdb's DAP adapter writes an uncaught exception to stderr, so it is
    -- part of the program output there.
    uncaught = case endEvent of
      Just e
        | field "kind" e == Just ("uncaught" :: Text) ->
            "Uncaught exception of type "
              <> fromMaybe "" (field "type" e)
              <> " was thrown!\n"
              <> fromMaybe "" (field "value" e)
              <> "\n"
      _ -> ""

    end = case (endEvent, waited) of
      (Just e, _) -> case field "kind" e :: Maybe Text of
        Just "finished" -> EndFinished Nothing
        Just "uncaught" -> EndFinished Nothing
        Just "stoplimit" -> EndStopLimit
        Just "failed" -> EndFailed ("the hdb script failed: " <> fromMaybe "" (field "message" e))
        _ -> EndFailed "the hdb script sent an end event that mistnet does not know"
      (Nothing, TimedOutWaiting True) -> EndTimeout (requestStopTimeout req)
      (Nothing, TimedOutWaiting False) ->
        EndFailed ("hdb did not finish loading the project within " <> tshow (requestLoadTimeout req) <> " s")
      _
        | started -> EndFailed ("hdb stopped before the end of the script. Its output:\n" <> hdbOutput)
        -- hdb prints its first prompt after it has loaded the project.
        | "(hdb) " `T.isInfixOf` hdbOutput ->
            EndFailed
              ( "hdb loaded the project but did not run the mistnet script. \
                \The backend script needs an hdb with the script API. hdb's output:\n"
                  <> hdbOutput
              )
        | otherwise -> EndLoadFailed hdbOutput

-- | Read one field of an event. 'Nothing' if it is missing or has another
-- type.
field :: FromJSON a => Text -> Value -> Maybe a
field name = either (const Nothing) Just . parseEither (withObject "event" (.: Key.fromText name))

decodeStop :: Value -> Maybe Stop
decodeStop event
  | eventKind event /= Just "stop" = Nothing
  | otherwise = either (const Nothing) Just (parseEither parser event)
  where
    parser :: Value -> Parser Stop
    parser = withObject "stop" $ \o -> do
      reason <- o .: "reason"
      exception <- o .:? "exception" >>= traverse (withObject "exception" exceptionInfo)
      frames <- o .: "frames" >>= traverse frame . zip [0 ..]
      locals <- o .: "locals" >>= traverse (withObject "local" local)
      values <- o .: "values" >>= traverse (withObject "value" value)
      problems <- o .: "problems"
      pure (Stop reason exception frames locals values problems)
    exceptionInfo o = ExceptionInfo <$> o .: "id" <*> o .:? "description" <*> o .:? "stackTrace"
    frame :: (Int, Value) -> Parser StackFrame
    frame (i, v) = flip (withObject "frame") v $ \o -> do
      path <- o .: "path"
      name <- o .: "name"
      StackFrame i name (if null path then Nothing else Just path) <$> o .: "line" <*> o .: "column"
    local o = do
      v <- o .: "value"
      Variable <$> o .: "name" <*> o .:? "type" <*> pure v <*> pure (v == "_")
    value o = do
      expression <- o .: "expr"
      problem <- o .:? "problem"
      case problem of
        Just text -> pure (expression, Left text)
        Nothing -> do
          result <- EvaluateResult <$> o .: "value" <*> o .:? "type"
          pure (expression, Right result)

-- | The program output in hdb's stdout. hdb prints its first prompt after
-- it has loaded the project, so the text before it is hdb's messages, for
-- example compiler warnings. After it, leave out the prompts and hdb's last
-- line.
cleanOutput :: Text -> Text
cleanOutput hdbOutput =
  case T.breakOn "(hdb) " hdbOutput of
    (_, rest) | T.null rest -> ""
    (_, rest) -> T.pack (unlines (mapMaybe clean (lines (T.unpack rest))))
  where
    clean line =
      let (hadPrompt, rest) = dropPrompts False line
       in if hadPrompt && (null rest || rest == "Exiting...") then Nothing else Just rest
    dropPrompts had line
      | Just rest <- stripPrefix' "(hdb) " line = dropPrompts True rest
      | Just rest <- stripPrefix' "(hdb)| " line = dropPrompts True rest
      | otherwise = (had, line)
    stripPrefix' = stripPrefix

tshow :: Show a => a -> Text
tshow = T.pack . show
