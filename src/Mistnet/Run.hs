{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A debug run: start hdb, load the project, run the program to its
-- stops, and look at each stop. The snapshot ("Mistnet.Snapshot") and the
-- session ("Mistnet.Session") both use it, so the rules of a run are in
-- one place:
--
-- * Let the program go on, evaluate and change the breakpoints only at a
--   stop.
-- * Keep the paths of the files where hdb has breakpoints, to remove them
--   later.
-- * Send no @disconnect@ while the program runs, or when it did not start.
--   'finishRun' says why.
module Mistnet.Run
  ( -- * Request
    SnapshotRequest (..)
  , BreakpointSpec (..)
  , ExceptionStops (..)
  , Seconds
  , defaultRequest
  , breakpointAt

    -- * What a run gives
  , BreakpointStatus (..)
  , Outcome (..)
  , Stop (..)
  , End (..)
  , isFailure
  , Frame (..)
  , Local (..)
  , Evaluation (..)
  , ExceptionInfo (..)

    -- * A run
  , Run
  , runRoot
  , withRun
  , Resume (..)
  , stepRun
  , evaluateInRun
  , setRunBreakpoints
  , newOutput
  , finishRun

    -- * Breakpoint paths
  , outsideProject
  , breakpointPaths
  , pathThroughProject

    -- * hdb's answers in mistnet's types
  , fromVariable
  , fromEvaluateResult
  ) where

import Control.Exception (bracket, finally)
import Control.Monad (forM, forM_, void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Aeson (Value (Null), object, (.=))
import Data.Either (fromRight, lefts)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Clock (getMonotonicTime)
import Mistnet.Dap.Client
import Mistnet.Dap.Message hiding (EvaluateResult (..), StackFrame (..), Variable (..))
import Mistnet.Dap.Message qualified as Dap
import Mistnet.Hdb
import Mistnet.Signals (stopOnSignal)
import System.Directory (canonicalizePath)
import System.FilePath (isAbsolute, joinPath, normalise, splitDirectories, takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)

data SnapshotRequest = SnapshotRequest
  { requestProjectRoot :: FilePath
  -- ^ The absolute path of the project folder.
  , requestEntryFile :: FilePath
  -- ^ The file with @main@, relative to the project folder.
  , requestArgs :: [Text]
  , requestBreakpoints :: [BreakpointSpec]
  , requestExceptionStops :: ExceptionStops
  , requestExpressions :: [Text]
  -- ^ mistnet evaluates them at each stop, in the top stack frame.
  , requestMaxStops :: Int
  -- ^ A snapshot ends after this many stops. A session does not use it.
  , requestLoadTimeout :: Seconds
  , requestStopTimeout :: Seconds
  , requestHdb :: Maybe FilePath
  -- ^ The hdb executable. 'Nothing' means @hdb@ on PATH.
  , requestTraceFile :: Maybe FilePath
  }
  deriving (Eq, Show)

data BreakpointSpec = BreakpointSpec
  { breakpointFile :: FilePath
  -- ^ Relative to the project folder, or absolute.
  , breakpointLine :: Int
  , breakpointCondition :: Maybe Text
  -- ^ Stop only when this Haskell expression is 'True'.
  , breakpointSkip :: Maybe Int
  -- ^ Skip the first N hits.
  }
  deriving (Eq, Show)

data ExceptionStops = NoExceptionStops | UncaughtExceptions | AllExceptions
  deriving (Eq, Show)

-- | A request with no breakpoints, one stop at most, and the default
-- timeouts.
defaultRequest :: FilePath -> FilePath -> SnapshotRequest
defaultRequest root entry =
  SnapshotRequest
    { requestProjectRoot = root
    , requestEntryFile = entry
    , requestArgs = []
    , requestBreakpoints = []
    , requestExceptionStops = NoExceptionStops
    , requestExpressions = []
    , requestMaxStops = 1
    , requestLoadTimeout = 300
    , requestStopTimeout = 60
    , requestHdb = Nothing
    , requestTraceFile = Nothing
    }

breakpointAt :: FilePath -> Int -> BreakpointSpec
breakpointAt file line = BreakpointSpec file line Nothing Nothing

-- | What happened after the start of a run, or after a step.
data Outcome
  = -- | The program stopped. The number counts the stops of the run.
    OutcomeStop Int Stop
  | -- | No stop and no end within the stop timeout. The program still runs.
    OutcomeRunning Seconds
  | -- | The program finished, or the run failed. The run is over.
    OutcomeEnd End
  deriving (Eq, Show)

data BreakpointStatus = BreakpointStatus
  { statusSpec :: BreakpointSpec
  , statusVerified :: Bool
  , statusLine :: Maybe Int
  -- ^ The line where hdb put the breakpoint.
  , statusMessage :: Maybe Text
  }
  deriving (Eq, Show)

data Stop = Stop
  { stopReason :: Text
  , stopException :: Maybe ExceptionInfo
  , stopFrames :: [Frame]
  -- ^ The stack, top frame first.
  , stopLocals :: [Local]
  , stopValues :: [(Text, Evaluation)]
  -- ^ Each expression of the request, and its result.
  , stopProblems :: [Text]
  -- ^ What mistnet could not get at this stop.
  }
  deriving (Eq, Show)

-- | A frame of the stack. It has no frame ID: hdb gives the frames new IDs
-- at each stop, and an old ID gives "not in scope" without an error. So
-- the ID stays in the core.
data Frame = Frame
  { frameName :: Text
  , framePath :: Maybe FilePath
  , frameLine :: Int
  , frameColumn :: Int
  }
  deriving (Eq, Show)

-- | A local variable at a stop.
data Local = Local
  { localName :: Text
  , localType :: Maybe Text
  , localValue :: Maybe Text
  -- ^ 'Nothing' when the program has not evaluated the value yet.
  }
  deriving (Eq, Show)

-- | The result of an expression.
data Evaluation
  = -- | mistnet got no result. The text says why.
    CouldNotEvaluate Text
  | -- | The evaluation threw an exception. The text describes it.
    Threw Text
  | -- | A value, and its type.
    Typed Text Text
  | -- | A result without a type: a GHC error, another abort, or no result.
    Untyped Text
  deriving (Eq, Show)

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

data End
  = -- | The program finished, with its exit code if hdb sent one.
    EndFinished (Maybe Int)
  | -- | mistnet ended the run after the last stop that was asked for.
    EndStopLimit
  | -- | No stop and no program end within the stop timeout.
    EndTimeout Seconds
  | -- | hdb could not load the project. The text is hdb's output, or the
    -- output of the failed @cabal@ command.
    EndLoadFailed Text
  | EndFailed Text
  deriving (Eq, Show)

-- | mistnet could not load the project or run the program.
isFailure :: End -> Bool
isFailure (EndLoadFailed _) = True
isFailure (EndFailed _) = True
isFailure _ = False

-- | A run of the program under hdb. 'withRun' gives one. Use it from one
-- thread only: its operations read and change its state in separate steps.
data Run = Run
  { runRequest :: SnapshotRequest
  -- ^ The request, with the real path of the project folder.
  , runState :: IORef RunState
  }

data RunState = RunState
  { statePhase :: Phase
  , stateStops :: Int
  -- ^ The number of stops so far.
  , stateShown :: Int
  -- ^ The length of the program output that 'newOutput' gave so far.
  , statePaths :: [FilePath]
  -- ^ The paths of the files where hdb has breakpoints.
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
  | -- | The program finished, or the run failed after the start.
    Over Client End

-- | The real path of the project folder.
runRoot :: Run -> FilePath
runRoot = requestProjectRoot . runRequest

-- | Start a run: find hdb, start it in the project folder, connect to it,
-- load the project, set the breakpoints, and wait for the first stop. Then
-- call the action with the run, the state of each breakpoint, and the
-- outcome of the wait. When the start fails, the outcome is 'OutcomeEnd'.
-- hdb stops when the action returns, also after an exception or a signal
-- ('stopOnSignal').
withRun :: SnapshotRequest -> (Run -> [BreakpointStatus] -> Outcome -> IO a) -> IO a
withRun given action = stopOnSignal $ do
  -- hdb names each module by a path that starts with its real current
  -- folder, and it compares paths as text. So take the symbolic links and
  -- the @..@ out of the project folder.
  root <- canonicalizePath (requestProjectRoot given)
  let req = given {requestProjectRoot = root}
      notStarted client end = do
        run <- newRun req (NotStarted client end) []
        action run [] (OutcomeEnd end)
  found <- findHdb (requestHdb req)
  case found of
    Left problem -> notStarted Nothing (EndFailed problem)
    Right hdb ->
      withSystemTempDirectory "mistnet" $ \tmp ->
        bracket (startHdb hdb root (tmp </> "hdb.log")) stopHdb $ \p -> do
          connected <- connectClient (requestTraceFile req) (hdbPort p) 30 (hdbRunning p)
          case connected of
            Left problem -> notStarted Nothing (EndFailed problem)
            Right client -> flip finally (closeClient client) $ do
              configured <- setUp client req
              case configured of
                Left failure -> withHdbOutput client failure >>= notStarted (Just client)
                Right (statuses, paths) -> do
                  run <- newRun req (Running client) paths
                  outcome <- waitForStop client (requestStopTimeout req) >>= settle run client
                  action run statuses outcome

newRun :: SnapshotRequest -> Phase -> [FilePath] -> IO Run
newRun req phase paths = Run req <$> newIORef (RunState phase 0 0 paths)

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
-- the program has no stop.
evaluateInRun :: Run -> [Text] -> IO (Maybe [(Text, Evaluation)])
evaluateInRun run expressions =
  phaseOf run >>= \case
    AtStop client thread -> Just <$> evaluateAtStop client thread expressions
    _ -> pure Nothing

-- | Replace all breakpoints at the stop. 'Nothing' when the program has no
-- stop: hdb does not answer @setBreakpoints@ while the program runs. A
-- failure ends the run.
setRunBreakpoints :: Run -> [BreakpointSpec] -> IO (Maybe (Either End [BreakpointStatus]))
setRunBreakpoints run specs =
  phaseOf run >>= \case
    AtStop client _ -> do
      old <- statePaths <$> readIORef (runState run)
      replaced <- replaceBreakpoints client (runRequest run) old specs
      case replaced of
        Right (statuses, paths) -> do
          modifyIORef' (runState run) (\s -> s {statePaths = paths})
          pure (Just (Right statuses))
        Left failure -> do
          setPhase run (Over client failure)
          pure (Just (Left failure))
    _ -> pure Nothing

-- | What the program wrote to stdout and stderr since the last call.
newOutput :: Run -> IO Text
newOutput run = do
  phase <- phaseOf run
  case clientOf phase of
    Nothing -> pure ""
    Just client -> do
      output <- programOutput client
      shown <- stateShown <$> readIORef (runState run)
      modifyIORef' (runState run) (\s -> s {stateShown = T.length output})
      pure (T.drop shown output)

-- | End the run: send @disconnect@ when hdb can answer it. Then give the
-- program output since the last 'newOutput'. hdb stops when 'withRun'
-- returns. Call this once, at the end.
finishRun :: Run -> IO Text
finishRun run = do
  phaseOf run >>= \case
    AtStop client _ -> disconnect client
    Over client _ -> disconnect client
    -- hdb does not answer while the program runs, while it loads the
    -- project, or after a compile error. Stopping hdb ends the run.
    Running _ -> pure ()
    NotStarted _ _ -> pure ()
  newOutput run

phaseOf :: Run -> IO Phase
phaseOf run = statePhase <$> readIORef (runState run)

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
    -- mistnet needs the thread to look at the stop and to go on.
    Nothing -> end (EndFailed "hdb did not say which thread stopped, so mistnet cannot go on")
    Just thread -> do
      stop <- inspectStop client (runRequest run) thread body
      stops <- (+ 1) . stateStops <$> readIORef (runState run)
      modifyIORef' (runState run) (\s -> s {statePhase = AtStop client thread, stateStops = stops})
      pure (OutcomeStop stops stop)
  Finished code -> end (EndFinished code)
  StillRunning seconds -> do
    setPhase run (Running client)
    pure (OutcomeRunning seconds)
  WaitFailed failure -> end failure
  where
    end e = setPhase run (Over client e) >> pure (OutcomeEnd e)

-- | What the program wrote to stdout and stderr so far.
programOutput :: Client -> IO Text
programOutput client = do
  output <- outputSoFar client
  pure (T.concat [outputLineText line | line <- output, isProgramOutput line])

-- | A failed load without its own text gets hdb's output. A cabal error
-- comes with its own text.
withHdbOutput :: Client -> End -> IO End
withHdbOutput client (EndLoadFailed given)
  | T.null given = do
      output <- outputSoFar client
      -- Leave out the long list of GHC flags that hdb prints first.
      pure
        $ EndLoadFailed
        $ T.concat
          [ outputLineText line
          | line <- output
          , not (isProgramOutput line)
          , not ("libdir:" `T.isPrefixOf` outputLineText line)
          ]
withHdbOutput _ end = pure end

isProgramOutput :: OutputLine -> Bool
isProgramOutput line = outputLineCategory line `elem` [Just "stdout", Just "stderr"]

-- | Start the debug session, and set the breakpoints. The first request
-- after @launch@ waits until hdb has loaded the project. The result has the
-- state of each breakpoint, and the paths of the files where hdb has
-- breakpoints now.
setUp :: Client -> SnapshotRequest -> IO (Either End ([BreakpointStatus], [FilePath]))
setUp client req = runExceptT $ do
  _ <- dap setUpEnd (request client replyTimeout "initialize" initializeArguments)
  _ <- dap setUpEnd (request client loadTime "launch" (launchArguments req))
  waitForInitialized
  _ <-
    dap loadEnd
      $ request client loadTime "setExceptionBreakpoints"
      $ object ["filters" .= exceptionFilters (requestExceptionStops req)]
  set <- setBreakpoints setUpEnd client req
  _ <- dap setUpEnd (request client replyTimeout "configurationDone" Null)
  pure set
  where
    loadTime = requestLoadTimeout req
    loadEnd (TimedOut _) =
      EndFailed ("hdb did not finish loading the project within " <> tshow loadTime <> " s")
    loadEnd err = setUpEnd err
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
setUpEnd (Failed _ message)
  | Just output <- cradleErrorOutput message = EndLoadFailed output
setUpEnd err = EndFailed (describeClientError err)

dap :: (ClientError -> End) -> IO (Either ClientError a) -> ExceptT End IO a
dap toEnd action = ExceptT (either (Left . toEnd) Right <$> action)

-- | Set the breakpoints of the request. The result has the state of each
-- breakpoint, and the paths of the files where hdb has breakpoints now.
--
-- A @setBreakpoints@ request replaces all breakpoints of its source. So
-- the breakpoints go in one request for each file, grouped by the real path
-- of the file. The text of the path can differ: @app/Main.hs@ and its
-- absolute path name the same file.
setBreakpoints ::
  (ClientError -> End) -> Client -> SnapshotRequest -> ExceptT End IO ([BreakpointStatus], [FilePath])
setBreakpoints toEnd client req = do
  let root = requestProjectRoot req
      indexed = zip [0 :: Int ..] (requestBreakpoints req)
  keyed <- liftIO $ forM indexed $ \(i, spec) -> do
    real <- canonicalizePath (root </> breakpointFile spec)
    pure (real, [(i, spec)])
  let byFile = Map.elems (Map.fromListWith (flip (++)) keyed)
  answers <- forM byFile $ \entries -> do
    let send path = do
          body <-
            dap toEnd
              $ request client replyTimeout "setBreakpoints"
              $ setBreakpointsArguments path (map snd entries)
          either
            (throwE . EndFailed . ("cannot read the reply to setBreakpoints: " <>) . T.pack)
            pure
            (fieldOf "breakpoints" body)
    paths <- liftIO (nub . concat <$> mapM (breakpointPaths root . breakpointFile . snd) entries)
    (replies, used) <- firstVerified send Nothing paths
    pure (zipWith status entries (map Just replies ++ repeat Nothing), used)
  pure (map snd (sortOn fst (concatMap fst answers)), mapMaybe snd answers)
  where
    -- hdb compares paths as text (hdb issue #422). So try each form of the
    -- path until hdb verifies a breakpoint. Without one, keep the first
    -- answer.
    firstVerified _ kept [] = pure (fromMaybe [] kept, Nothing)
    firstVerified send kept (path : rest) = do
      replies <- send path
      if any breakpointResultVerified replies
        then pure (replies, Just path)
        else firstVerified send (Just (fromMaybe replies kept)) rest
    status (i, spec) (Just (BreakpointResult verified line message)) =
      (i, BreakpointStatus spec verified line message)
    status (i, spec) Nothing =
      (i, BreakpointStatus spec False Nothing (Just "hdb sent no answer for this breakpoint"))

-- | What happened while mistnet waited for a stop.
data Wait
  = Stopped StoppedBody
  | Finished (Maybe Int)
  | -- | No stop and no end within the timeout.
    StillRunning Seconds
  | WaitFailed End

-- | How the program goes on from a stop.
data Resume
  = -- | Run to the next breakpoint, or to the end.
    ResumeContinue
  | -- | Go to the next line of the same function.
    ResumeNext
  | -- | Go to the next place where hdb can stop, also inside a function
    -- that the line calls.
    ResumeStepIn
  deriving (Eq, Show)

-- | Let the program go on from a stop of the thread, and wait for the next
-- stop or the end within the timeout.
resume :: Client -> Seconds -> Resume -> Int -> IO Wait
resume client seconds how thread = do
  sent <- request client replyTimeout command (object ["threadId" .= thread])
  case sent of
    -- The program ended at once. The terminated event waits in the queue.
    Left Ended -> waitForStop client seconds
    Left err -> pure (WaitFailed (EndFailed (describeClientError err)))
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

-- | Replace the breakpoints at a stop. Remove the breakpoints of the old
-- paths, and set the new ones. hdb does not answer while the program runs,
-- so call this only at a stop.
replaceBreakpoints ::
  Client -> SnapshotRequest -> [FilePath] -> [BreakpointSpec] -> IO (Either End ([BreakpointStatus], [FilePath]))
replaceBreakpoints client req oldPaths specs = runExceptT $ do
  forM_ oldPaths $ \path ->
    dap failure (request client replyTimeout "setBreakpoints" (setBreakpointsArguments path []))
  setBreakpoints failure client req {requestBreakpoints = specs}
  where
    failure = EndFailed . describeClientError

-- | Wait for a stop or for the end of the program. Other events do not
-- count, and they do not extend the timeout.
waitForStop :: Client -> Seconds -> IO Wait
waitForStop client seconds = do
  deadline <- (+ fromIntegral seconds) <$> getMonotonicTime
  let loop exitCode = do
        now <- getMonotonicTime
        if now >= deadline
          then pure (timedOut exitCode)
          else do
            event <- nextEvent client (max 1 (ceiling (deadline - now)))
            case event of
              Left (TimedOut _) -> pure (timedOut exitCode)
              Left err -> pure (WaitFailed (EndFailed (describeClientError err)))
              Right e -> case eventName e of
                "stopped" -> pure $ case fromBody (eventBody e) of
                  Right body -> Stopped body
                  Left problem -> WaitFailed (EndFailed ("cannot read the stopped event: " <> T.pack problem))
                "exited" -> loop (either (const exitCode) (Just . exitedCode) (fromBody (eventBody e)))
                "terminated" -> pure (Finished exitCode)
                _ -> loop exitCode
      -- An exit code without a terminated event still means that the program finished.
      timedOut (Just code) = Finished (Just code)
      timedOut Nothing = StillRunning seconds
  loop Nothing

-- | Collect the exception, the stack, the local variables and the values of
-- the expressions. Lazy variables stay unevaluated: mistnet never expands
-- them, because an expansion that throws ends the hdb session (hdb issue
-- #405). Values come from @evaluate@ only.
inspectStop :: Client -> SnapshotRequest -> Int -> StoppedBody -> IO Stop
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
stackOf :: Client -> Int -> IO (Either Text [Dap.StackFrame])
stackOf client thread = query client "stackTrace" (object ["threadId" .= thread]) (fieldOf "stackFrames")

-- | The variables of the scopes that hdb marks as cheap, one level deep.
localsOf :: Client -> Int -> IO (Either Text [Dap.Variable])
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
query :: Client -> Text -> Value -> (Value -> Either String a) -> IO (Either Text a)
query client command arguments decode = do
  reply <- request client replyTimeout command arguments
  pure $ case reply of
    Left err -> Left (describeClientError err)
    Right body -> either (Left . (("cannot read the reply to " <> command <> ": ") <>) . T.pack) Right (decode body)

-- | The wait for the reply to a request that has no timeout of its own.
-- The project load and @disconnect@ have their own timeouts.
replyTimeout :: Seconds
replyTimeout = 30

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

launchArguments :: SnapshotRequest -> Value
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

setBreakpointsArguments :: FilePath -> [BreakpointSpec] -> Value
setBreakpointsArguments path specs =
  object
    [ "source" .= object ["name" .= takeFileName path, "path" .= path]
    , "breakpoints" .= map breakpoint specs
    , "sourceModified" .= False
    ]
  where
    breakpoint spec =
      object $
        ["line" .= breakpointLine spec]
          ++ ["condition" .= condition | Just condition <- [breakpointCondition spec]]
          ++ ["hitCondition" .= tshow skip | Just skip <- [breakpointSkip spec]]

-- | Is the file of a breakpoint outside the project folder? The check
-- compares whole folder names, so @/w/project2@ is outside @/w/proj@.
outsideProject :: FilePath -> FilePath -> Bool
outsideProject root file
  | isAbsolute file = isJust (pathThroughProject root file)
  | otherwise = take 1 (splitDirectories (normalise file)) == [".."]

-- | The paths that mistnet tries for the file of a breakpoint, in this
-- order: the path as the user wrote it, the real path (without symbolic
-- links and @..@), and the path through the project folder
-- ('pathThroughProject'). A relative path has one form only.
breakpointPaths :: FilePath -> FilePath -> IO [FilePath]
breakpointPaths root file
  | isAbsolute file = do
      real <- canonicalizePath file
      pure (nub ([file, real] ++ maybeToList (pathThroughProject root real)))
  | otherwise = pure [root </> file]

-- | For an absolute path outside the project folder: the same file as a
-- path through the project folder, for example @PROJECT/../lib/src/Lib.hs@.
-- hdb knows a module by this form when @cabal.project@ names its package as
-- @../lib@.
pathThroughProject :: FilePath -> FilePath -> Maybe FilePath
pathThroughProject root file
  | isAbsolute file && not (null rootRest) =
      Just (root </> joinPath (replicate (length rootRest) ".." ++ fileRest))
  | otherwise = Nothing
  where
    rootParts = splitDirectories (normalise root)
    fileParts = splitDirectories (normalise file)
    common = length (takeWhile id (zipWith (==) rootParts fileParts))
    rootRest = drop common rootParts
    fileRest = drop common fileParts

tshow :: Show a => a -> Text
tshow = T.pack . show
