{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A debug run: connect to hdb, load the project, run the program to its
-- stops, and look at each stop. The snapshot ("Mistnet.Snapshot") and the
-- session ("Mistnet.Session") both use it, so the rules of a run are in
-- one place:
--
-- * Let the program go on, evaluate and change the breakpoints only at a
--   stop.
-- * A stop needs hdb: when the connection closes at a stop, or hdb ends the
--   debug session there, the run is over. 'phaseOf' looks for this.
-- * A run that started ends in one place, 'endRun'. It decides how the run
--   ended, also when the program ended.
-- * Keep the files where hdb has breakpoints, to remove them later.
-- * Send no @disconnect@ while the program runs, or when it did not start.
--   'finishRun' says why.
--
-- The types of a run are in "Mistnet.Run.Types". The breakpoints are in
-- "Mistnet.Breakpoints".
module Mistnet.Run
  ( -- * A run
    Run
  , runRoot
  , Connector
  , hdbConnector
  , withRun
  , stepRun
  , evaluateInRun
  , setRunBreakpoints
  , newOutput
  , finishRun
  ) where

import Control.Exception (bracket, finally)
import Control.Monad (forM, void)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE, withExceptT)
import Data.Aeson (Value (Null), object, (.=))
import Data.Either (fromRight, lefts)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Maybe (listToMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Clock (getMonotonicTime)
import Mistnet.Breakpoints (BreakpointFiles, noBreakpointFiles, replaceBreakpoints)
import Mistnet.Dap.Client
import Mistnet.Dap.Message hiding (EvaluateResult (..), StackFrame (..), Variable (..))
import Mistnet.Dap.Message qualified as Dap
import Mistnet.Hdb
import Mistnet.Run.Types
import Mistnet.Signals (stopOnSignal)
import Network.Socket (PortNumber)
import System.Directory (canonicalizePath)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

-- | A run of the program under hdb. 'withRun' gives one. Use it from one
-- thread only: its operations read and change its state in separate steps.
data Run = Run
  { runRequest :: RunRequest
  -- ^ The request, with the real path of the project folder.
  , runState :: IORef RunState
  }

data RunState = RunState
  { statePhase :: Phase
  , stateStops :: Int
  -- ^ The number of stops so far.
  , stateShown :: Int
  -- ^ The length of the program output that 'newOutput' gave so far.
  , stateFiles :: BreakpointFiles
  -- ^ The files where hdb has breakpoints.
  }

-- | Where the program is. Each phase holds the client, when there is one.
data Phase
  = -- | The program did not start: mistnet found no hdb, could not connect
    -- to it ('Nothing'), or the set-up failed.
    NotStarted (Maybe Client) End
  | -- | The program stopped. The thread of the stop.
    AtStop Client Int
  | -- | No stop and no end within the stop timeout: the program runs.
    Running Client
  | -- | The program ended, or the run failed after the start. mistnet has
    -- sent @disconnect@ ('endRun').
    Over Client End

-- | The real path of the project folder.
runRoot :: Run -> FilePath
runRoot = requestProjectRoot . runRequest

-- | Where a run connects to. The connector calls the action once, with the
-- port of a DAP server on 127.0.0.1 and a check if the server still runs,
-- or with the failure when there is no server. When the action returns,
-- also after an exception, the connector stops what it started.
-- 'hdbConnector' is the real one. A test can give a DAP peer of its own.
type Connector = forall a. RunRequest -> (Either Failure (PortNumber, IO Bool) -> IO a) -> IO a

-- | Find hdb, and start it in the project folder. hdb stops when the action
-- returns, also after an exception or a signal ('stopOnSignal').
hdbConnector :: Connector
hdbConnector req action = stopOnSignal $ do
  found <- findHdb (requestHdb req)
  case found of
    Nothing -> action (Left (NoHdb (requestHdb req)))
    Just hdb ->
      withSystemTempDirectory "mistnet" $ \tmp ->
        bracket (startHdb hdb (requestProjectRoot req) (tmp </> "hdb.log")) stopHdb $ \p ->
          action (Right (hdbPort p, hdbRunning p))

-- | Start a run: connect to the server of the connector, load the project,
-- set the breakpoints, and wait for the first stop. Then call the action
-- with the run, the state of each breakpoint, and the outcome of the wait.
-- When the start fails, the outcome is 'OutcomeEnd'. When the action
-- returns, the connection closes, and then the connector cleans up.
withRun :: Connector -> RunRequest -> (Run -> [BreakpointStatus] -> Outcome -> IO a) -> IO a
withRun connect given action = do
  -- hdb names each module by a path that starts with its real current
  -- folder, and it compares paths as text. So take the symbolic links and
  -- the @..@ out of the project folder.
  root <- canonicalizePath (requestProjectRoot given)
  let req = given {requestProjectRoot = root}
      notStarted client end = do
        run <- newRun req (NotStarted client end) noBreakpointFiles
        action run [] (OutcomeEnd end)
  connect req $ \case
    Left failure -> notStarted Nothing (EndFailed failure)
    Right (port, stillRuns) -> do
      connected <- connectClient (requestTraceFile req) port 30 stillRuns
      case connected of
        Left problem -> notStarted Nothing (EndFailed (NoConnection problem))
        Right client -> flip finally (closeClient client) $ do
          configured <- setUp client req
          case configured of
            Left end -> withHdbOutput client end >>= notStarted (Just client)
            Right (statuses, files) -> do
              run <- newRun req (Running client) files
              outcome <- waitForStop client (requestStopTimeout req) >>= settle run client
              action run statuses outcome

newRun :: RunRequest -> Phase -> BreakpointFiles -> IO Run
newRun req phase files = Run req <$> newIORef (RunState phase 0 0 files)

-- | Let the program go on from the stop, and wait for the next stop or the
-- end. While the program runs (after a stop timeout), only wait again: hdb
-- does nothing on @pause@.
stepRun :: Run -> Resume -> IO Outcome
stepRun run how =
  phaseOf run >>= \case
    AtStop client thread -> resume client seconds how thread >>= settle run client
    Running client -> waitForStop client seconds >>= settle run client
    NotStarted _ end -> pure (OutcomeEnd end)
    Over _ end -> pure (OutcomeEnd end)
  where
    seconds = requestStopTimeout (runRequest run)

-- | Evaluate the expressions in the top frame of the stop. 'Nothing' when
-- the program has no stop. With an 'End', the run is over: the values are
-- what mistnet got before.
evaluateInRun :: Run -> [Text] -> IO (Maybe ([(Text, Evaluation)], Maybe End))
evaluateInRun run expressions =
  phaseOf run >>= \case
    AtStop client thread -> do
      values <- evaluateAtStop client thread expressions
      Just . (values,) <$> endOf run
    Over _ end -> pure (Just ([], Just end))
    _ -> pure Nothing

-- | Replace all breakpoints at the stop. 'Nothing' when the program has no
-- stop: hdb does not answer @setBreakpoints@ while the program runs. A
-- failure ends the run.
setRunBreakpoints :: Run -> [BreakpointSpec] -> IO (Maybe (Either End [BreakpointStatus]))
setRunBreakpoints run specs =
  phaseOf run >>= \case
    AtStop client _ -> do
      old <- stateFiles <$> readIORef (runState run)
      replaced <- replaceBreakpoints client (runRoot run) old specs
      case replaced of
        Right (statuses, files) -> do
          modifyIORef' (runState run) (\s -> s {stateFiles = files})
          pure (Just (Right statuses))
        Left failure -> Just . Left <$> endRun run client failure
    Over _ end -> pure (Just (Left end))
    _ -> pure Nothing

-- | What the program wrote to stdout and stderr since the last call.
newOutput :: Run -> IO Text
newOutput run = do
  phase <- statePhase <$> readIORef (runState run)
  case clientOf phase of
    Nothing -> pure ""
    Just client -> do
      output <- programOutput client
      shown <- stateShown <$> readIORef (runState run)
      modifyIORef' (runState run) (\s -> s {stateShown = T.length output})
      pure (T.drop shown output)

-- | End the run: send @disconnect@ when hdb can answer it. Then give the
-- program output since the last 'newOutput'. The connector cleans up when
-- 'withRun' returns. Call this once, at the end.
finishRun :: Run -> IO Text
finishRun run = do
  phaseOf run >>= \case
    AtStop client _ -> disconnect client
    -- 'endRun' has sent it.
    Over _ _ -> pure ()
    -- hdb does not answer while the program runs, while it loads the
    -- project, or after a compile error. Stopping hdb ends the run.
    Running _ -> pure ()
    NotStarted _ _ -> pure ()
  newOutput run

-- | Where the program is now. A stop needs hdb: when the connection closed
-- or the debug session ended since the program stopped, the run is over.
phaseOf :: Run -> IO Phase
phaseOf run = do
  phase <- statePhase <$> readIORef (runState run)
  case phase of
    AtStop client _ ->
      sessionOver client >>= \case
        Nothing -> pure phase
        Just err -> Over client <$> endRun run client (ClientFailure err)
    _ -> pure phase

-- | The run is over: decide how it ended, and keep it. The failure is what
-- mistnet saw. When hdb ended the debug session, hdb knows more, so its
-- word counts. hdb 0.15.0.0 sends @terminated@ in two cases:
--
-- * The program ended. Then hdb sends an @exited@ event just after it.
-- * hdb's own debugger thread died, for example when a value threw while hdb
--   read it. Then hdb sends no @exited@ event.
--
-- hdb sends both events before it reads the next request. So the reply to
-- @disconnect@ shows that no @exited@ event will come.
endRun :: Run -> Client -> Failure -> IO End
endRun run client failure = do
  -- Ask before the disconnect: that also ends the debug session.
  over <- sessionOver client
  disconnect client
  end <- if over == Just Ended then endByHdb client else pure (EndFailed failure)
  setPhase run (Over client end)
  pure end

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

-- | The end of the run, if it is over.
endOf :: Run -> IO (Maybe End)
endOf run =
  phaseOf run >>= \case
    NotStarted _ end -> pure (Just end)
    Over _ end -> pure (Just end)
    AtStop _ _ -> pure Nothing
    Running _ -> pure Nothing

clientOf :: Phase -> Maybe Client
clientOf = \case
  NotStarted client _ -> client
  AtStop client _ -> Just client
  Running client -> Just client
  Over client _ -> Just client

setPhase :: Run -> Phase -> IO ()
setPhase run phase = modifyIORef' (runState run) (\s -> s {statePhase = phase})

-- | The outcome of a wait. It also keeps the new phase.
settle :: Run -> Client -> Wait -> IO Outcome
settle run client waited = case waited of
  Stopped body -> case stoppedThreadId body of
    Nothing -> OutcomeEnd <$> endRun run client NoThread
    Just thread -> do
      stop <- inspectStop client (runRequest run) thread body
      stops <- (+ 1) . stateStops <$> readIORef (runState run)
      modifyIORef' (runState run) (\s -> s {statePhase = AtStop client thread, stateStops = stops})
      maybe (OutcomeStop stops stop) (OutcomeLastStop stops stop) <$> endOf run
  StillRunning seconds -> do
    setPhase run (Running client)
    pure (OutcomeRunning seconds)
  NoStop failure -> OutcomeEnd <$> endRun run client failure

-- | What the program wrote to stdout and stderr so far.
programOutput :: Client -> IO Text
programOutput client = do
  output <- outputSoFar client
  pure (T.concat [outputLineText line | line <- output, isProgramOutput line])

-- | A failed load without its own text gets hdb's output. A cabal error
-- comes with its own text.
withHdbOutput :: Client -> End -> IO End
withHdbOutput client (EndLoadFailed given)
  | T.null given = EndLoadFailed . T.concat <$> hdbMessages client
withHdbOutput _ end = pure end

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

isProgramOutput :: OutputLine -> Bool
isProgramOutput line = outputLineCategory line `elem` [Just "stdout", Just "stderr"]

-- | Start the debug session, and set the breakpoints. The first request
-- after @launch@ waits until hdb has loaded the project. The result has the
-- state of each breakpoint, and the files where hdb has breakpoints now.
setUp :: Client -> RunRequest -> IO (Either End ([BreakpointStatus], BreakpointFiles))
setUp client req = runExceptT $ do
  _ <- dap setUpEnd (request client replyTimeout "initialize" initializeArguments)
  _ <- dap setUpEnd (request client loadTime "launch" (launchArguments req))
  waitForInitialized
  _ <-
    dap loadEnd
      $ request client loadTime "setExceptionBreakpoints"
      $ object ["filters" .= exceptionFilters (requestExceptionStops req)]
  set <-
    withExceptT breakpointsEnd $
      ExceptT (replaceBreakpoints client (requestProjectRoot req) noBreakpointFiles (requestBreakpoints req))
  _ <- dap setUpEnd (request client replyTimeout "configurationDone" Null)
  pure set
  where
    loadTime = requestLoadTimeout req
    loadEnd (NoReply _ _) = EndFailed (LoadTimeout loadTime)
    loadEnd err = setUpEnd err
    breakpointsEnd (ClientFailure err) = setUpEnd err
    breakpointsEnd failure = EndFailed failure
    waitForInitialized = do
      event <- dap setUpEnd (nextEvent client loadTime)
      case eventName event of
        "initialized" -> pure ()
        "terminated" -> throwE (EndLoadFailed "")
        _ -> waitForInitialized

-- | An error during the set-up. If the session ended, hdb could not load
-- the project.
setUpEnd :: ClientError -> End
setUpEnd Ended = EndLoadFailed ""
setUpEnd (Failed _ (Just message))
  | Just output <- cradleErrorOutput message = EndLoadFailed output
setUpEnd err = EndFailed (ClientFailure err)

dap :: (ClientError -> End) -> IO (Either ClientError a) -> ExceptT End IO a
dap toEnd action = ExceptT (either (Left . toEnd) Right <$> action)

-- | What happened while mistnet waited for a stop.
data Wait
  = Stopped StoppedBody
  | -- | No stop and no end within the timeout.
    StillRunning Seconds
  | -- | No stop will come: the debug session ended, or the wait failed.
    -- 'endRun' decides how the run ended.
    NoStop Failure

-- | Let the program go on from a stop of the thread, and wait for the next
-- stop or the end within the timeout.
resume :: Client -> Seconds -> Resume -> Int -> IO Wait
resume client seconds how thread = do
  sent <- request client replyTimeout command (object ["threadId" .= thread])
  case sent of
    Left err -> pure (NoStop (ClientFailure err))
    Right _ -> waitForStop client seconds
  where
    command = case how of
      ResumeContinue -> "continue"
      ResumeNext -> "next"
      ResumeStepIn -> "stepIn"

-- | Evaluate the expressions in the top frame of the stop of the thread.
-- hdb gives the frames new IDs at each stop, and an old ID gives no error,
-- only "not in scope". So ask for the stack first.
evaluateAtStop :: Client -> Int -> [Text] -> IO [(Text, Evaluation)]
evaluateAtStop client thread expressions = do
  frames <- stackOf client thread
  case frames of
    Left problem -> pure [(expression, CouldNotEvaluate problem) | expression <- expressions]
    Right list -> evaluateAll client (Dap.frameId <$> listToMaybe list) expressions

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
                "stopped" -> pure $ case fromBody (eventBody e) of
                  Right body -> Stopped body
                  Left problem -> NoStop (UnreadableStoppedEvent (T.pack problem))
                "exited" -> pure (NoStop (ClientFailure Ended))
                "terminated" -> pure (NoStop (ClientFailure Ended))
                _ -> loop
  loop

-- | Collect the exception, the stack, the local variables and the values of
-- the expressions. Lazy variables stay unevaluated: mistnet never expands
-- them, because an expansion that throws ends the hdb session (hdb issue
-- #405). Values come from @evaluate@ only.
inspectStop :: Client -> RunRequest -> Int -> StoppedBody -> IO Stop
inspectStop client req thread body = do
  exception <-
    if stoppedReason body == "exception"
      then Just <$> query client "exceptionInfo" (object ["threadId" .= thread]) fromBody
      else pure Nothing
  frames <- stackOf client thread
  let top = either (const Nothing) (fmap Dap.frameId . listToMaybe) frames
  locals <- maybe (pure (Right [])) (localsOf client) top
  values <- evaluateAll client top (requestExpressions req)
  pure
    Stop
      { stopReason = stoppedReason body
      , stopException = exception >>= either (const Nothing) Just
      , stopFrames = map fromStackFrame (fromRight [] frames)
      , stopLocals = map fromVariable (fromRight [] locals)
      , stopValues = values
      , stopProblems = lefts ([void frames, void locals] ++ maybeToList (void <$> exception))
      }

-- | The stack of the thread, top frame first.
stackOf :: Client -> Int -> IO (Either Failure [Dap.StackFrame])
stackOf client thread = query client "stackTrace" (object ["threadId" .= thread]) (fieldOf "stackFrames")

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
