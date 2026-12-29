{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The text that mistnet prints for a snapshot and for the answers of a
-- session. The CLI and the MCP server both print this text. The core gives
-- its failures as values, and this module writes their sentences.
--
-- Paths inside the project folder are relative to it, everywhere, also in
-- the program output.
module Mistnet.Render
  ( renderSnapshot
  , renderSessionReply
  ) where

import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Breakpoints (renderBreakpointSpec)
import Mistnet.Run.Types
import Mistnet.Session
import Mistnet.Snapshot
import System.FilePath (addTrailingPathSeparator)

renderSnapshot :: SnapshotResult -> Text
renderSnapshot result =
  relative
    (resultProjectRoot result)
    (T.unlines (breakpointLines ++ stopLines ++ conditionErrorLines ++ outputLines ++ endLines ++ noteLines))
  where
    stops = resultStops result
    breakpointLines = breakpointSection (resultBreakpoints result)
    stopLines = concat (zipWith renderStop [1 :: Int ..] stops)
    conditionErrorLines = conditionErrorSection (resultConditionErrors result)
    outputLines =
      programOutputSection (null stops && snapshotFailed (resultEnd result)) (resultOutput result)
    endLines = snapshotEndLines (length stops) (resultEnd result)
    noteLines = unevaluatedNote stops ++ unknownTypeNote (concatMap stopValues stops)

-- | Paths inside the project folder become relative to it.
relative :: FilePath -> Text -> Text
relative root = T.replace (T.pack (addTrailingPathSeparator root)) ""

-- | The state of each breakpoint. Without breakpoints, there is no section.
breakpointSection :: [BreakpointStatus] -> [Text]
breakpointSection [] = []
breakpointSection statuses = "Breakpoints:" : map breakpointStatusLine statuses ++ [""]

-- | Errors from evaluating breakpoint conditions. Without errors, there is
-- no section. Show at most 5 distinct errors: an exception that names a
-- value gives a new text at each hit, which can flood a reply in a loop.
conditionErrorSection :: [Text] -> [Text]
conditionErrorSection [] = []
conditionErrorSection errors =
  "Breakpoint condition errors:"
    : concatMap (indentBlock "  " . textLines) shown
    ++ ["  (and " <> tshow (length rest) <> " more)" | not (null rest)]
    ++ [""]
  where
    (shown, rest) = splitAt maxConditionErrors errors
    maxConditionErrors = 5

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

unevaluatedNote :: [Stop] -> [Text]
unevaluatedNote stops
  | any hasUnevaluated stops =
      ["", "Note: _ is a value that the program has not evaluated yet. Ask for an expression to evaluate it."]
  | otherwise = []
  where
    hasUnevaluated stop = any (isNothing . localValue) (stopLocals stop)

unknownTypeNote :: [(Text, Evaluation)] -> [Text]
unknownTypeNote values
  | any (hasUnknownRuntimeType . snd) values =
      [ ""
      , "Note: GHC does not know a type that an expression needs."
          <> " Break in a caller where the type is known, or give the type from the source, not from Locals,"
          <> " for example show (Unsafe.Coerce.unsafeCoerce ids :: Set.Set Id)."
          <> " A wrong type can crash the program."
      ]
  | otherwise = []
  where
    hasUnknownRuntimeType = \case
      Untyped message -> any (`T.isInfixOf` message) unknownTypeTexts
      _ -> False
    unknownTypeTexts = ["Cannot resolve unknown runtime type", "is an interactive-debugger skolem"]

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
    -- The note about _ comes only at the first stop, not after each stop.
    answerLines (Started statuses outcome errors output) =
      breakpointSection statuses
        ++ outcomeLines outcome (conditionErrorSection errors ++ startOutput outcome output)
        ++ stopNotes outcome
    answerLines (StartFailed exit) = [failedLine (startFailure exit), "The session is over."]
    answerLines (Moved outcome errors output) =
      outcomeLines outcome (conditionErrorSection errors ++ newOutputSection output) ++ stopNotes outcome
    answerLines (Evaluated values) = valueLines values ++ unknownTypeNote values
    answerLines (EvaluatedLast values end output) =
      -- Without values, hdb was gone before the evaluation.
      (if null values then [] else valueLines values)
        ++ newOutputSection output
        ++ overLines end
        ++ unknownTypeNote values
    answerLines (BreakpointsSet statuses) = breakpointReplyLines statuses
    answerLines (BreakpointsSetBeforeStart statuses) =
      breakpointReplyLines statuses
        ++ if any statusVerified statuses
          then []
          else ["", "The program has not started. Without a verified breakpoint, a step can run it to the end."]
    answerLines ProgramNotStarted =
      [ "The program has not started, so there is no stop."
          <> " Set breakpoints and step to start the program, or end the session."
      ]
    answerLines ProgramRuns =
      ["The program runs, so there is no stop. Step to wait for a stop, or end the session."]
    answerLines (EndedOnRequest errors output) =
      conditionErrorSection errors
        ++ newOutputSection output
        ++ ["End: mistnet ended the session. The program did not finish."]

    breakpointReplyLines [] = ["Breakpoints: none"]
    breakpointReplyLines statuses = "Breakpoints:" : map breakpointStatusLine statuses

    stopNotes outcome = firstStopNote outcome ++ stopUnknownTypeNote outcome

    firstStopNote (OutcomeStop 1 stop) = unevaluatedNote [stop]
    firstStopNote (OutcomeLastStop 1 stop _) = unevaluatedNote [stop]
    firstStopNote _ = []

    stopUnknownTypeNote = unknownTypeNote . concatMap stopValues . outcomeStop

    outcomeStop (OutcomeStop _ stop) = [stop]
    outcomeStop (OutcomeLastStop _ stop _) = [stop]
    outcomeStop _ = []

    outcomeLines (OutcomeStop n stop) output =
      renderStop n stop ++ output ++ ["The session is open, and the program is stopped."]
    outcomeLines (OutcomeLastStop n stop end) output = renderStop n stop ++ output ++ overLines end
    outcomeLines OutcomeNotStarted output =
      output
        ++ [ "hdb verified no breakpoint, so mistnet did not start the program."
               <> " The session is open."
               <> " Set breakpoints and step to start the program, or end the session."
           ]
    outcomeLines (OutcomeRunning seconds) output =
      output
        ++ [ "The program did not stop or finish within "
               <> tshow seconds
               <> " s. It still runs, and the session is open."
               <> " Step to wait for a stop, or end the session."
           ]
    outcomeLines (OutcomeEnd end) output = output ++ overLines end

    valueLines values = "Expressions:" : concatMap (indentBlock "  " . valueText) values

    overLines end = renderEnd end ++ ["The session is over."]

    -- The first answer shows the output as a snapshot does. When mistnet did
    -- not start the program, do not say "none" about its output.
    startOutput OutcomeNotStarted = programOutputSection True
    startOutput (OutcomeEnd end) = programOutputSection (runFailed end)
    startOutput _ = programOutputSection False

    -- Later answers show only new output.
    newOutputSection output
      | T.null output = []
      | otherwise = outputSection "New program output" output

    startFailure (ExitFailed problem) = "the session failed before its first stop: " <> problem
    startFailure ExitEnded = "the session stopped before its first stop"
    startFailure (ExitIdle _) = "the session stopped before its first stop"

-- | A time in minutes when it is a whole number of minutes, else in seconds.
duration :: Seconds -> Text
duration seconds
  | seconds >= 60 && seconds `mod` 60 == 0 = plural (seconds `div` 60) "minute"
  | otherwise = plural seconds "second"

-- | The line of one breakpoint.
breakpointStatusLine :: BreakpointStatus -> Text
breakpointStatusLine status = "  " <> renderBreakpointSpec (statusSpec status) <> "  " <> describe
  where
    describe = case statusAnswer status of
      Verified (Just line)
        | line /= breakpointLine (statusSpec status) -> "verified, hdb moved it to line " <> tshow line
      Verified _ -> "verified"
      Replaced later ->
        "not active: replaced by " <> renderBreakpointSpec later <> " (hdb keeps one breakpoint for each place)"
      NotVerified message -> "not verified: " <> message
      CannotStop hint -> "not verified: hdb cannot stop at this line" <> maybe "" hintText hint
      NoAnswer -> "not verified: hdb sent no answer for this breakpoint"
      SkipWithCondition -> "not verified: hdb does not support skip together with if. Use only one of them"

-- | The hint for a file outside the project folder.
hintText :: PathHint -> Text
hintText hint =
  ", or hdb knows this file by another path. The file is outside the project folder: " <> case hint of
    TryAbsolutePath -> "try its absolute path"
    TryCabalProjectPath -> "write the path as cabal.project writes the package, for example ../lib/src/Lib.hs"

renderStop :: Int -> Stop -> [Text]
renderStop n stop =
  ("Stop " <> tshow n <> ": " <> stopReason stop)
    : exceptionLines (stopException stop)
    ++ section "Stack" (map frameText (stopFrames stop))
    ++ section "Locals" (map localText (stopLocals stop))
    ++ (if null (stopValues stop) then [] else section "Expressions" (map valueText (stopValues stop)))
    ++ map (("  Problem: " <>) . failureText) (stopProblems stop)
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

frameText :: Frame -> [Text]
frameText frame =
  [ frameName frame
      <> "  "
      <> maybe "" (\path -> T.pack path <> ":") (framePath frame)
      <> tshow (frameLine frame)
      <> ":"
      <> tshow (frameColumn frame)
  ]

-- | A value that the program has not evaluated yet shows as @_@.
localText :: Local -> [Text]
localText local =
  textLines (localName local <> maybe "" (" :: " <>) (localType local) <> " = " <> maybe "_" cutValue (localValue local))

-- | hdb answers one request after the other, and it cannot cancel an
-- evaluation. So an @evaluate@ request without a reply in time blocks later
-- requests. In a session, an @evaluate@ timeout keeps the session open. A
-- step or a breakpoint change without a reply ends it.
valueText :: (Text, Evaluation) -> [Text]
valueText (expression, evaluation) =
  textLines $ case evaluation of
    CouldNotEvaluate (ClientFailure err@(NoReply "evaluate" _)) ->
      couldNotEvaluate
        ( clientErrorText err
            <> ". hdb may still evaluate this expression, or one before it."
            <> " Later requests wait for it. If it does not finish, start again without it."
            <> " In a session, evaluate again to wait."
            <> " A step or breakpoint change without an answer ends the session."
        )
    CouldNotEvaluate failure -> couldNotEvaluate (failureText failure)
    Threw exception -> expression <> ": the evaluation threw an exception: " <> exception
    Typed value valueType -> expression <> " :: " <> valueType <> " = " <> cutValue value
    Untyped value -> expression <> ": " <> value
  where
    couldNotEvaluate problem = expression <> ": mistnet could not evaluate it: " <> problem

-- | Cut a long value so that one value does not hide the rest of the stop.
-- hdb prints a 'String' and a 'Text' with 'show', so the cut counts quotes
-- and escapes. With 'show' in the hint, 'drop' counts the same text.
cutValue :: Text -> Text
cutValue value
  | total <= maxValueChars = value
  | otherwise =
      T.take maxValueChars value
        <> "\n(cut: "
        <> thousands maxValueChars
        <> " of "
        <> thousands total
        <> " characters. Ask for a part, for example take 500 (drop "
        <> tshow maxValueChars
        <> " (show (EXPR))).)"
  where
    maxValueChars = 2000
    total = T.length value

thousands :: Int -> Text
thousands = T.reverse . T.intercalate "," . T.chunksOf 3 . T.reverse . tshow

-- | The end of a snapshot. The number counts its stops.
snapshotEndLines :: Int -> SnapshotEnd -> [Text]
snapshotEndLines stops = \case
  RunEnded end -> renderEnd end
  StopLimit ->
    ["End: mistnet ended the session after " <> plural stops "stop" <> ". The program did not finish."]
  StopTimeout seconds ->
    ["End: the program did not stop or finish within " <> tshow seconds <> " s. mistnet ended the session."]

renderEnd :: End -> [Text]
renderEnd = \case
  EndFinished -> ["End: the program finished."]
  EndThrew -> ["End: the program ended with an uncaught exception. The program output shows it."]
  EndLoadFailed output -> "End: hdb could not load the project. Its output:" : map (indent "  ") (textLines output)
  EndAborted message
    | T.null message -> [aborted]
    | otherwise -> (aborted <> " Its last message:") : map (indent "  ") (textLines message)
  EndFailed failure -> [failedLine (failureText failure)]
  where
    aborted = "End: hdb ended the debug session before the program finished."

failedLine :: Text -> Text
failedLine problem = "End: mistnet failed: " <> problem

failureText :: Failure -> Text
failureText = \case
  NoHdb (Just path) -> "cannot find hdb at " <> T.pack path
  NoHdb Nothing -> "cannot find hdb on PATH. Install hdb 0.15.0.0, or give the path to hdb."
  NoConnection HdbExited -> "hdb exited before it accepted a connection"
  NoConnection (NotAccepted seconds) -> "hdb did not accept a connection within " <> tshow seconds <> " s"
  LoadTimeout seconds -> "hdb did not finish loading the project within " <> tshow seconds <> " s"
  ClientFailure err -> clientErrorText err
  UnreadableReply command problem -> "cannot read the reply to " <> command <> ": " <> problem
  UnreadableStoppedEvent problem -> "cannot read the stopped event: " <> problem
  NoThread -> "hdb did not say which thread stopped, so mistnet cannot go on"

clientErrorText :: ClientError -> Text
clientErrorText = \case
  NoReply command seconds -> "hdb did not answer the " <> command <> " request within " <> tshow seconds <> " s"
  NoEvent seconds -> "hdb sent no event within " <> tshow seconds <> " s"
  Closed (SendFailed problem) -> "sending to hdb failed: " <> problem
  Closed (ReadFailed problem) -> "reading from hdb failed: " <> problem
  Closed (BadHeader problem) -> "bad DAP header from hdb: " <> problem
  Closed (BadMessage problem) -> "bad DAP message from hdb: " <> problem
  Closed ClosedByHdb -> "hdb closed the connection"
  Ended -> "the debug session ended"
  Failed command message -> "hdb could not do " <> command <> ": " <> fromMaybe "no message" message

plural :: Int -> Text -> Text
plural 1 word = "1 " <> word
plural n word = tshow n <> " " <> word <> "s"

textLines :: Text -> [Text]
textLines text = case T.lines (T.stripEnd text) of
  [] -> [""]
  ls -> ls

tshow :: Show a => a -> Text
tshow = T.pack . show
