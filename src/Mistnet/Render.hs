{-# LANGUAGE OverloadedStrings #-}

-- | The text that mistnet prints for a snapshot and for the answers of a
-- session. The CLI and the MCP server both print this text.
--
-- Paths inside the project folder are relative to it, everywhere, also in
-- the program output.
module Mistnet.Render
  ( renderSnapshot
  , renderSessionReply
  , renderBreakpointSpec
  ) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Dap.Client (Seconds)
import Mistnet.Session
import Mistnet.Snapshot
import System.FilePath (addTrailingPathSeparator, isAbsolute)

renderSnapshot :: SnapshotResult -> Text
renderSnapshot result =
  relative (resultProjectRoot result) (T.unlines (breakpointLines ++ stopLines ++ outputLines ++ endLines ++ noteLines))
  where
    breakpointLines = breakpointSection (resultProjectRoot result) (resultBreakpoints result)
    stopLines = concat (zipWith renderStop [1 :: Int ..] (resultStops result))
    outputLines =
      programOutputSection (null (resultStops result) && isFailure (resultEnd result)) (resultOutput result)
    endLines = renderEnd (length (resultStops result)) (resultEnd result)
    noteLines = unevaluatedNote (resultStops result)

-- | Paths inside the project folder become relative to it.
relative :: FilePath -> Text -> Text
relative root = T.replace (T.pack (addTrailingPathSeparator root)) ""

-- | The state of each breakpoint. Without breakpoints, there is no section.
breakpointSection :: FilePath -> [BreakpointStatus] -> [Text]
breakpointSection _ [] = []
breakpointSection root statuses = "Breakpoints:" : statusLines root statuses ++ [""]

-- | The program output of a snapshot, or of the start of a session. The
-- 'Bool' says that the session failed before its first stop: in most cases
-- the program did not start then, so do not say "none" about its output.
programOutputSection :: Bool -> Text -> [Text]
programOutputSection failedBeforeFirstStop output
  | not (T.null output) = outputSection "Program output" output
  | failedBeforeFirstStop = []
  | otherwise = ["Program output: none", ""]

outputSection :: Text -> Text -> [Text]
outputSection title output = (title <> ":") : map (indent "  ") (textLines output) ++ [""]

isFailure :: End -> Bool
isFailure (EndLoadFailed _) = True
isFailure (EndFailed _) = True
isFailure _ = False

unevaluatedNote :: [Stop] -> [Text]
unevaluatedNote stops
  | any hasUnevaluated stops =
      ["", "Note: _ is a value that the program has not evaluated yet. Ask for an expression to evaluate it."]
  | otherwise = []
  where
    hasUnevaluated stop = any ((== "_") . variableValue) (stopLocals stop)

-- | The text of an answer of a session. The program output is the output
-- since the last answer.
renderSessionReply :: Reply -> Text
renderSessionReply (NoSession exit) =
  "There is no open session. " <> case exit of
    ExitEnded -> "Start a session first.\n"
    ExitIdle idle -> "The last session ended after " <> duration idle <> " without a call. Start a new session.\n"
    ExitFailed problem -> "The last session failed: " <> problem <> ". Start a new session.\n"
renderSessionReply (Reply root answer) = relative root (T.unlines (answerLines answer))
  where
    -- The note about _ comes only in the first answer, not after each stop.
    answerLines (Started statuses outcome output) =
      breakpointSection root statuses ++ outcomeLines outcome (startOutput outcome output) ++ note outcome
    answerLines (Moved outcome output) = outcomeLines outcome (newOutput output)
    answerLines (Evaluated values) = "Expressions:" : concatMap (indentBlock "  " . valueText) values
    answerLines (BreakpointsSet []) = ["Breakpoints: none"]
    answerLines (BreakpointsSet statuses) = "Breakpoints:" : statusLines root statuses
    answerLines ProgramRuns =
      ["The program runs, so there is no stop. Step to wait for a stop, or end the session."]
    answerLines (EndedOnRequest output) =
      newOutput output ++ ["End: mistnet ended the session. The program did not finish."]

    note (OutcomeStop _ stop) = unevaluatedNote [stop]
    note _ = []

    outcomeLines (OutcomeStop n stop) output =
      renderStop n stop ++ output ++ ["The session is open, and the program is stopped."]
    outcomeLines (OutcomeRunning seconds) output =
      output
        ++ [ "The program did not stop or finish within "
               <> tshow seconds
               <> " s. It still runs, and the session is open."
               <> " Step to wait for a stop, or end the session."
           ]
    outcomeLines (OutcomeEnd end) output = output ++ renderEnd 0 end ++ ["The session is over."]

    -- The first answer shows the output as a snapshot does.
    startOutput (OutcomeEnd end) = programOutputSection (isFailure end)
    startOutput _ = programOutputSection False

    -- Later answers show only new output.
    newOutput output
      | T.null output = []
      | otherwise = outputSection "New program output" output

-- | A time in minutes when it is a whole number of minutes, else in seconds.
duration :: Seconds -> Text
duration seconds
  | seconds >= 60 && seconds `mod` 60 == 0 = plural (seconds `div` 60) "minute"
  | otherwise = plural seconds "second"

-- | A breakpoint in the syntax of the CLI: @FILE:LINE [skip N] [if CONDITION]@.
renderBreakpointSpec :: BreakpointSpec -> Text
renderBreakpointSpec spec =
  T.pack (breakpointFile spec)
    <> ":"
    <> tshow (breakpointLine spec)
    <> maybe "" ((" skip " <>) . tshow) (breakpointSkip spec)
    <> maybe "" (" if " <>) (breakpointCondition spec)

statusLines :: FilePath -> [BreakpointStatus] -> [Text]
statusLines root statuses = map (statusLine' root statuses) statuses

-- | The line of one breakpoint. The list has all breakpoints of the answer.
statusLine' :: FilePath -> [BreakpointStatus] -> BreakpointStatus -> Text
statusLine' root statuses status = "  " <> renderBreakpointSpec (statusSpec status) <> "  " <> describe
  where
    describe
      | statusVerified status
      , Just line <- statusLine status
      , line /= breakpointLine (statusSpec status) =
          "verified, hdb moved it to line " <> tshow line
      | statusVerified status = "verified"
      | otherwise =
          "not verified: " <> fromMaybe ("hdb cannot stop at this line" <> otherPath) (statusMessage status)
    file = breakpointFile (statusSpec status)
    fileIsKnown = any (\other -> statusVerified other && breakpointFile (statusSpec other) == file) statuses
    -- hdb gives the same answer for a line without code and for a file that
    -- it knows by another path (hdb issue #422). This happens only for a
    -- file outside the project folder. If hdb verified another breakpoint in
    -- the same file, it knows the file, so the line has no code.
    otherPath
      | not (outsideProject root file) || fileIsKnown = ""
      | isAbsolute file =
          ", or hdb knows this file by another path. The file is outside the project folder:"
            <> " write the path as cabal.project writes the package, for example ../lib/src/Lib.hs"
      | otherwise =
          ", or hdb knows this file by another path. The file is outside the project folder:"
            <> " try its absolute path"

renderStop :: Int -> Stop -> [Text]
renderStop n stop =
  ("Stop " <> tshow n <> ": " <> stopReason stop)
    : exceptionLines (stopException stop)
    ++ section "Stack" (map frameText (stopFrames stop))
    ++ section "Locals" (map variableText (stopLocals stop))
    ++ (if null (stopValues stop) then [] else section "Expressions" (map valueText (stopValues stop)))
    ++ map ("  Problem: " <>) (stopProblems stop)
    ++ [""]

exceptionLines :: Maybe ExceptionInfo -> [Text]
exceptionLines Nothing = []
exceptionLines (Just info) =
  indentBlock "  " (textLines ("Exception: " <> exceptionId info <> maybe "" (": " <>) (exceptionDescription info)))
    ++ maybe [] (map (indent "    ") . textLines) (exceptionStackTrace info)

section :: Text -> [[Text]] -> [Text]
section title [] = ["  " <> title <> ": none"]
section title items = ("  " <> title <> ":") : concatMap (indentBlock "    ") items

-- | Indent the first line with the prefix, and the other lines with two more
-- spaces.
indentBlock :: Text -> [Text] -> [Text]
indentBlock _ [] = []
indentBlock prefix (first : rest) = indent prefix first : map (indent (prefix <> "  ")) rest

-- | Add the prefix to a line. An empty line stays empty, so that no line
-- ends with spaces.
indent :: Text -> Text -> Text
indent prefix line
  | T.null line = ""
  | otherwise = prefix <> line

frameText :: StackFrame -> [Text]
frameText frame =
  [ frameName frame
      <> "  "
      <> maybe "" (\path -> T.pack path <> ":") (framePath frame)
      <> tshow (frameLine frame)
      <> ":"
      <> tshow (frameColumn frame)
  ]

variableText :: Variable -> [Text]
variableText v =
  textLines (variableName v <> maybe "" (" :: " <>) (variableType v) <> " = " <> variableValue v)

valueText :: (Text, Either Text EvaluateResult) -> [Text]
valueText (expression, Left problem) =
  textLines (expression <> ": mistnet could not evaluate it: " <> problem)
valueText (expression, Right (EvaluateResult value valueType)) =
  textLines $ case valueType of
    Just "SomeException" -> expression <> ": the evaluation threw an exception: " <> value
    Just t | not (T.null t) -> expression <> " :: " <> t <> " = " <> value
    _ -> expression <> ": " <> value

renderEnd :: Int -> End -> [Text]
renderEnd stops end = case end of
  EndFinished (Just code) -> ["End: the program finished with exit code " <> tshow code <> "."]
  EndFinished Nothing -> ["End: the program finished."]
  EndStopLimit ->
    ["End: mistnet ended the session after " <> plural stops "stop" <> ". The program did not finish."]
  EndTimeout seconds ->
    ["End: the program did not stop or finish within " <> tshow seconds <> " s. mistnet ended the session."]
  EndLoadFailed output -> "End: hdb could not load the project. Its output:" : map (indent "  ") (textLines output)
  EndFailed problem -> ["End: mistnet failed: " <> problem]

plural :: Int -> Text -> Text
plural 1 word = "1 " <> word
plural n word = tshow n <> " " <> word <> "s"

textLines :: Text -> [Text]
textLines text = case T.lines (T.stripEnd text) of
  [] -> [""]
  ls -> ls

tshow :: Show a => a -> Text
tshow = T.pack . show
