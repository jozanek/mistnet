{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | How hdb talks: the requests that load a project, let the program go on
-- and look at a stop, and what hdb's answers mean. "Mistnet.Run" has the
-- rules of a run, and it asks this module in mistnet's own words. The
-- breakpoints have their own rules, in "Mistnet.Breakpoints".
--
-- Four rules are for the caller:
--
-- * hdb answers 'goOn', 'lookAt' and 'evaluateAt' only at a stop.
-- * A 'StopPoint' is good only until the program goes on.
-- * 'endBeforeStart' is for a run after the load and before 'startProgram'.
-- * 'endDebugSession' is only for a run that started: hdb may not answer
--   @disconnect@ before that. Send no request after it.
module Mistnet.Hdb.Dialect
  ( -- * The start
    setUp
  , startProgram

    -- * To the next stop
  , Wait (..)
  , StopPoint
  , waitForStop
  , goOn

    -- * At a stop
  , lookAt
  , evaluateAt

    -- * The end
  , endBeforeStart
  , endDebugSession

    -- * Output
  , programOutput
  , conditionErrors
  , distinctConditionErrors
  ) where

import Control.Monad (forM, guard, void)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE, withExceptT)
import Data.Aeson (Value (Null), object, (.=))
import Data.Char (isDigit)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Either (fromRight, lefts)
import Data.List (isInfixOf)
import Data.Maybe (isNothing, listToMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Clock (getMonotonicTime)
import Mistnet.Breakpoints (Breakpoints, newBreakpoints, replaceBreakpoints)
import Mistnet.Dap.Client
  ( Client
  , OutputLine (..)
  , disconnect
  , exitCode
  , nextEvent
  , outputSoFar
  , replyTimeout
  , request
  , sessionOver
  )
import Mistnet.Dap.Message hiding (EvaluateResult (..), StackFrame (..), Variable (..))
import Mistnet.Dap.Message qualified as Dap
import Mistnet.Run.Types
import System.FilePath ((</>))

-- | Load the project, and set the breakpoints of the request. It does not
-- start the program yet: 'startProgram' sends @configurationDone@. hdb takes
-- breakpoints only after the load and before the start. The first request
-- after @launch@ waits until hdb has loaded the project. The request must
-- have the real path of the project folder. The result has the breakpoints
-- of this connection, and the state of each breakpoint.
setUp :: Client -> RunRequest -> IO (Either End (Breakpoints, [BreakpointStatus]))
setUp client req = do
  breakpoints <- newBreakpoints client (requestProjectRoot req)
  done <- runExceptT $ do
    ask ClientFailure (request client replyTimeout "initialize" initializeArguments)
    ask ClientFailure (request client loadTime "launch" (launchArguments req))
    waitForInitialized
    ask loadFailure
      $ request client loadTime "setExceptionBreakpoints"
      $ object ["filters" .= exceptionFilters (requestExceptionStops req)]
    statuses <- ExceptT (replaceBreakpoints breakpoints (requestBreakpoints req))
    pure (breakpoints, statuses)
  either (fmap Left . setUpEnd client) (pure . Right) done
  where
    loadTime = requestLoadTimeout req
    loadFailure (NoReply _ _) = LoadTimeout loadTime
    loadFailure err = ClientFailure err
    ask toFailure = void . withExceptT toFailure . ExceptT
    waitForInitialized = do
      event <- withExceptT ClientFailure (ExceptT (nextEvent client loadTime))
      case eventName event of
        "initialized" -> pure ()
        "terminated" -> throwE (ClientFailure Ended)
        _ -> waitForInitialized

-- | Start the loaded program. Before this, hdb still takes @setBreakpoints@.
startProgram :: Client -> IO (Either Failure ())
startProgram client =
  runExceptT (void (withExceptT ClientFailure (ExceptT (request client replyTimeout "configurationDone" Null))))

-- | How a failure during the set-up ends the run. If the session ended, hdb
-- could not load the project, and its output says why. A cabal error comes
-- as a failed reply, with its own text. When hdb wrote messages before it
-- refused a request, hdb could not load the project either. Keep those
-- messages, and add the error text if hdb has not printed it yet.
setUpEnd :: Client -> Failure -> IO End
setUpEnd client = \case
  ClientFailure Ended -> EndLoadFailed . T.concat <$> hdbMessages client
  ClientFailure (Failed _ (Just message))
    | Just output <- cradleErrorOutput message -> pure (EndLoadFailed output)
  failure@(ClientFailure (Failed _ maybeMessage)) -> do
    messages <- hdbMessages client
    let collected = T.concat messages
    pure $
      if T.null collected
        then EndFailed failure
        else EndLoadFailed (addReplyMessage messages collected maybeMessage)
  failure -> pure (EndFailed failure)

-- | Add the error text of a failed set-up reply to hdb's output, when hdb
-- has not printed that text yet.
addReplyMessage :: [Text] -> Text -> Maybe Text -> Text
addReplyMessage messages collected = \case
  Just message
    | not (T.null (T.strip message))
    , let trimmed = T.dropWhile (== '\n') (T.stripEnd message)
    , not (alreadyInMessages trimmed) ->
        joinLines collected message
  _ -> collected
  where
    alreadyInMessages trimmed =
      any ((== trimmed) . T.dropWhile (== '\n') . T.stripEnd) messages
        || T.lines trimmed `isInfixOf` T.lines collected
    joinLines before after
      | "\n" `T.isSuffixOf` before || "\n" `T.isPrefixOf` after = before <> after
      | otherwise = before <> "\n" <> after

-- | hdb reports a failed load of the project (for example a @cabal@ error)
-- as the text of a Haskell record of hie-bios:
-- @CradleError {..., cradleErrorStderr = [...], ...}@. Return the output of
-- the failed command as lines of text. Leave out the entries that only
-- repeat the command and its environment. The result is 'Nothing' when the
-- message is not such a record, or when it has no other output.
cradleErrorOutput :: Text -> Maybe Text
cradleErrorOutput message = do
  guard ("CradleError" `T.isPrefixOf` message)
  -- Without the marker, the text after it is empty, and 'reads' finds no list.
  let (_, afterMarker) = T.breakOn marker message
  (entries, _) <- listToMaybe (reads (T.unpack (T.drop (T.length marker) afterMarker)) :: [([String], String)])
  let commandOutput = takeWhile (/= environmentHeader) (map T.pack entries)
      output = T.strip (T.unlines (concatMap T.lines (filter keep commandOutput)))
  guard (not (T.null output))
  Just output
  where
    marker = "cradleErrorStderr = "
    -- The variables that hie-bios set for the command come after this entry.
    environmentHeader = "Process Environment:"
    keep entry = not (any (`T.isPrefixOf` entry) ["Failed to run ", "Failed command: "])

-- | What the program wrote to stdout and stderr so far.
programOutput :: Client -> IO Text
programOutput client = do
  output <- outputSoFar client
  pure (T.concat [outputLineText line | line <- output, isProgramOutput line])

-- | Each complete error of a breakpoint condition so far, oldest first,
-- without deduplication. At each failed hit, hdb sends one @output@ event
-- without a category for each line: the first starts with
-- @Evaluation of conditional breakpoint expression failed with @, then any
-- continuation lines, and @Ignoring...\n@ at the end. Other messages of hdb
-- have the category @console@ and can come between the lines of an error,
-- so read only lines without a category. Leave out an error that has no
-- @Ignoring...\n@ yet, so a half-received error at a stop timeout waits for
-- its remaining lines.
conditionErrors :: Client -> IO [Text]
conditionErrors client = do
  output <- outputSoFar client
  pure (parseConditionErrors [outputLineText line | line <- output, isNothing (outputLineCategory line)])

parseConditionErrors :: [Text] -> [Text]
parseConditionErrors [] = []
parseConditionErrors (line : rest)
  | Just first <- T.stripPrefix prefix line =
      case span isContinuation rest of
        (more, next : after)
          | next == ignoring ->
              let message = T.stripEnd (T.concat (first : more))
               in [message | not (T.null message)] ++ parseConditionErrors after
        (_, after) -> parseConditionErrors after
  | otherwise = parseConditionErrors rest
  where
    prefix = "Evaluation of conditional breakpoint expression failed with "
    ignoring = "Ignoring...\n"
    isContinuation next = next /= ignoring && not (prefix `T.isPrefixOf` next)

-- | Keep the first occurrence of each distinct condition error. When a
-- condition throws an exception, GHC names @interactive:Ghci1@,
-- @interactive:Ghci2@, and so on in the backtrace at each hit; treat those
-- module numbers as one message.
distinctConditionErrors :: [Text] -> [Text]
distinctConditionErrors = nubOrdOn conditionKey
  where
    conditionKey text = case T.splitOn marker text of
      [] -> []
      first : rest -> first : map (T.dropWhile isDigit) rest
    marker = "interactive:Ghci"

-- | hdb's own messages so far, oldest first, without the long list of GHC
-- flags that hdb prints first.
hdbMessages :: Client -> IO [Text]
hdbMessages client = do
  output <- outputSoFar client
  pure
    [ outputLineText line
    | line <- output
    , not (isProgramOutput line)
    , not ("libdir:" `T.isPrefixOf` outputLineText line)
    ]

-- | Output with another category, or without one, is a message of hdb.
isProgramOutput :: OutputLine -> Bool
isProgramOutput line = outputLineCategory line `elem` [Just "stdout", Just "stderr"]

-- | What happened while mistnet waited for a stop.
data Wait
  = Stopped StopPoint
  | -- | No stop and no end within the timeout.
    StillRunning Seconds
  | -- | No stop will come: the debug session ended, or the wait failed.
    -- 'endDebugSession' decides how the run ended.
    NoStop Failure

-- | Where the program stopped: hdb needs it to look at the stop and to go on.
data StopPoint = StopPoint
  { pointThread :: Int
  , pointReason :: Text
  }

-- | Wait for a stop or for the end of the debug session: a @terminated@ or
-- an @exited@ event, in any order. Other events do not count, and they do
-- not extend the timeout.
waitForStop :: Client -> Seconds -> IO Wait
waitForStop client seconds = do
  deadline <- (+ fromIntegral seconds) <$> getMonotonicTime
  let loop = do
        now <- getMonotonicTime
        if now >= deadline
          then pure (StillRunning seconds)
          else do
            event <- nextEvent client (max 1 (ceiling (deadline - now)))
            case event of
              Left (NoEvent _) -> pure (StillRunning seconds)
              Left err -> pure (NoStop (ClientFailure err))
              Right e -> case eventName e of
                "stopped" -> pure (either NoStop Stopped (stopPoint (eventBody e)))
                "exited" -> pure (NoStop (ClientFailure Ended))
                "terminated" -> pure (NoStop (ClientFailure Ended))
                _ -> loop
  loop

-- | Read the body of a @stopped@ event.
stopPoint :: Value -> Either Failure StopPoint
stopPoint body = case fromBody body of
  Left problem -> Left (UnreadableStoppedEvent (T.pack problem))
  Right stopped -> case stoppedThreadId stopped of
    Nothing -> Left NoThread
    Just thread -> Right (StopPoint thread (stoppedReason stopped))

-- | Let the program go on from a stop, and wait for the next stop or the end
-- within the timeout.
goOn :: Client -> StopPoint -> Seconds -> Resume -> IO Wait
goOn client point seconds how = do
  sent <- request client replyTimeout command (threadArguments point)
  case sent of
    Left err -> pure (NoStop (ClientFailure err))
    Right _ -> waitForStop client seconds
  where
    command = case how of
      ResumeContinue -> "continue"
      ResumeNext -> "next"
      ResumeStepIn -> "stepIn"

-- | Collect the exception, the stack, the local variables and the values of
-- the expressions. Lazy variables stay unevaluated: mistnet never expands
-- them, because an expansion that throws ends the hdb session (hdb issue
-- #405). Values come from @evaluate@ only.
lookAt :: Client -> StopPoint -> [Text] -> IO Stop
lookAt client point expressions = do
  exception <-
    if pointReason point == "exception"
      then Just <$> query client "exceptionInfo" (threadArguments point) fromBody
      else pure Nothing
  frames <- stackOf client point
  let top = either (const Nothing) topFrame frames
  locals <- maybe (pure (Right [])) (localsOf client) top
  values <- evaluateAll client top expressions
  pure
    Stop
      { stopReason = pointReason point
      , stopException = exception >>= either (const Nothing) Just
      , stopFrames = map fromStackFrame (fromRight [] frames)
      , stopLocals = map fromVariable (fromRight [] locals)
      , stopValues = values
      , stopProblems = lefts ([void frames, void locals] ++ maybeToList (void <$> exception))
      }

-- | Evaluate the expressions in the top frame of the stop. hdb gives the
-- frames new IDs at each stop, and an old ID gives no error, only "not in
-- scope". So ask for the stack first.
evaluateAt :: Client -> StopPoint -> [Text] -> IO [(Text, Evaluation)]
evaluateAt client point expressions = do
  frames <- stackOf client point
  case frames of
    Left problem -> pure [(expression, CouldNotEvaluate problem) | expression <- expressions]
    Right list -> evaluateAll client (topFrame list) expressions

-- | Decide how a run ended when it failed after the load and before
-- 'startProgram'. Send no @disconnect@: the program did not start.
endBeforeStart :: Client -> Failure -> IO End
endBeforeStart client failure = do
  over <- sessionOver client
  if over == Just Ended then endByHdb client else pure (EndFailed failure)

-- | Send @disconnect@, and decide how the run ended. The failure is what
-- mistnet saw. When hdb ended the debug session, hdb knows more, so its
-- word counts. hdb 0.15.0.0 sends @terminated@ in two cases:
--
-- * The program ended. Then hdb sends an @exited@ event just after it.
-- * hdb's own debugger thread died, for example when a value threw while hdb
--   read it. Then hdb sends no @exited@ event.
--
-- hdb sends both events before it reads the next request. So the reply to
-- @disconnect@ shows that no @exited@ event will come.
endDebugSession :: Client -> Failure -> IO End
endDebugSession client failure = do
  -- Ask before the disconnect: that also ends the debug session.
  over <- sessionOver client
  disconnect client
  if over == Just Ended then endByHdb client else pure (EndFailed failure)

-- | How the run ended, when hdb ended the debug session. The codes are
-- hdb's own, not the exit codes of the program: 0 when @main@ returned, 42
-- when the program threw an exception, also for @exitWith@, and 43 when hdb
-- could not run the program.
endByHdb :: Client -> IO End
endByHdb client =
  exitCode client >>= \case
    Just 0 -> pure EndFinished
    Just 42 -> pure EndThrew
    _ -> EndAborted . last . ("" :) <$> hdbMessages client

-- | The stack at the stop, top frame first.
stackOf :: Client -> StopPoint -> IO (Either Failure [Dap.StackFrame])
stackOf client point = query client "stackTrace" (threadArguments point) (fieldOf "stackFrames")

-- | The ID of the top frame.
topFrame :: [Dap.StackFrame] -> Maybe Int
topFrame = fmap Dap.frameId . listToMaybe

-- | The variables of the scopes that hdb marks as cheap, one level deep.
localsOf :: Client -> Int -> IO (Either Failure [Dap.Variable])
localsOf client frame = do
  scopes <- query client "scopes" (object ["frameId" .= frame]) (fieldOf "scopes")
  case scopes of
    Left problem -> pure (Left problem)
    Right list -> do
      variables <- forM [s | s <- list, not (scopeExpensive s)] $ \s ->
        query client "variables" (object ["variablesReference" .= scopeReference s]) (fieldOf "variables")
      pure (concat <$> sequence variables)

-- | Evaluate each expression in the frame, one after the other.
evaluateAll :: Client -> Maybe Int -> [Text] -> IO [(Text, Evaluation)]
evaluateAll client frame expressions =
  forM expressions $ \expression -> (,) expression <$> evaluateIn client frame expression

evaluateIn :: Client -> Maybe Int -> Text -> IO Evaluation
evaluateIn client frame expression =
  either CouldNotEvaluate fromEvaluateResult <$> query client "evaluate" arguments fromBody
  where
    arguments =
      object $
        ["expression" .= expression, "context" .= ("repl" :: Text)]
          ++ ["frameId" .= f | Just f <- [frame]]

-- | Send a request, and decode its reply.
query :: Client -> Text -> Value -> (Value -> Either String a) -> IO (Either Failure a)
query client command arguments decode = do
  reply <- request client replyTimeout command arguments
  pure $ case reply of
    Left err -> Left (ClientFailure err)
    Right body -> either (Left . UnreadableReply command . T.pack) Right (decode body)

fromStackFrame :: Dap.StackFrame -> Frame
fromStackFrame f =
  Frame
    { frameName = Dap.frameName f
    , framePath = Dap.framePath f
    , frameLine = Dap.frameLine f
    , frameColumn = Dap.frameColumn f
    }

-- | hdb marks a value that the program has not evaluated yet as lazy
-- (@presentationHint.lazy@), and sends @_@ as its value.
fromVariable :: Dap.Variable -> Local
fromVariable v =
  Local
    { localName = Dap.variableName v
    , localType = Dap.variableType v
    , localValue = if Dap.variableLazy v then Nothing else Just (Dap.variableValue v)
    }

-- | hdb also answers with success when the evaluation fails, so only the
-- type and the reference tell the cases apart. When the evaluation threw,
-- hdb gives the type @SomeException@ and the reference 0. A value of type
-- @SomeException@ gets a new reference, because hdb can expand it. An
-- empty type means a GHC error, another abort, or no result. An error
-- reply from hdb becomes 'CouldNotEvaluate' in 'evaluateIn'.
--
-- hdb takes the references, the frame IDs and the breakpoint IDs from one
-- counter that starts at 0. So at most one reply in each hdb run has a
-- real reference 0. mistnet asks for the stack before it evaluates, so a
-- frame or a breakpoint usually takes it. At a stop without frames, with
-- no verified breakpoint, the first expandable result gets the 0. If it
-- has the type @SomeException@, it shows as thrown.
fromEvaluateResult :: Dap.EvaluateResult -> Evaluation
fromEvaluateResult (Dap.EvaluateResult value valueType reference) = case valueType of
  Just "SomeException" | reference == 0 -> Threw value
  Just t | not (T.null t) -> Typed value t
  _ -> Untyped value

threadArguments :: StopPoint -> Value
threadArguments point = object ["threadId" .= pointThread point]

initializeArguments :: Value
initializeArguments =
  object
    [ "adapterID" .= ("haskell-debugger" :: Text)
    , "clientID" .= ("mistnet" :: Text)
    , "clientName" .= ("mistnet" :: Text)
    , "linesStartAt1" .= True
    , "columnsStartAt1" .= True
    , "pathFormat" .= ("path" :: Text)
    , "supportsRunInTerminalRequest" .= False
    ]

launchArguments :: RunRequest -> Value
launchArguments req =
  object
    [ "request" .= ("launch" :: Text)
    , "projectRoot" .= requestProjectRoot req
    , "entryFile" .= (requestProjectRoot req </> requestEntryFile req)
    , "entryPoint" .= ("main" :: Text)
    , "entryArgs" .= requestArgs req
    , -- Compiler errors without color codes.
      "extraGhcArgs" .= (["-fdiagnostics-color=never"] :: [Text])
    ]

exceptionFilters :: ExceptionStops -> [Text]
exceptionFilters NoExceptionStops = []
exceptionFilters UncaughtExceptions = ["break-on-error"]
exceptionFilters AllExceptions = ["break-on-exception"]
