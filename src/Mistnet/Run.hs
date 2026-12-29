{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A debug run: connect to hdb, load the project, run the program to its
-- stops, and look at each stop. The snapshot ("Mistnet.Snapshot") and the
-- session ("Mistnet.Session") both use it, so the rules of a run are in
-- one place:
--
-- * Start or resume the program in every live phase; change the breakpoints
--   before the program starts and at a stop; evaluate only at a stop.
-- * Before the start and at a stop, the run needs hdb: when the connection
--   closes or hdb ends the debug session there, the run is over. 'phaseOf'
--   looks for this.
-- * A run that started ends in one place, 'endRun', also when the program
--   ended. A run that failed after the load and before the start ends in
--   'failBeforeStart', without @disconnect@.
-- * Send no @disconnect@ while the program runs, or when it did not start.
--   'finishRun' says why.
--
-- The types of a run are in "Mistnet.Run.Types". The requests to hdb, and
-- what its answers mean, are in "Mistnet.Hdb.Dialect". The breakpoints are
-- in "Mistnet.Breakpoints".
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
  , newConditionErrors
  , newOutput
  , finishRun
  ) where

import Control.Exception (bracket, finally)
import Data.Foldable (traverse_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Breakpoints (Breakpoints, replaceBreakpoints)
import Mistnet.Dap.Client (Client, closeClient, connectClient, disconnect, sessionOver)
import Mistnet.Hdb
import Mistnet.Hdb.Dialect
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
  , stateExpressions :: [Text]
  -- ^ The expressions to evaluate at each stop.
  , stateStops :: Int
  -- ^ The number of stops so far.
  , stateConditionErrors :: Int
  -- ^ The number of condition error occurrences that 'newConditionErrors'
  -- read so far.
  , stateShown :: Int
  -- ^ The length of the program output that 'newOutput' gave so far.
  }

-- | An hdb with a loaded project: the client, and the breakpoints that hdb
-- has. They begin and end together.
data Live = Live
  { liveClient :: Client
  , liveBreakpoints :: Breakpoints
  }

-- | Where the program is. Each phase holds the client, when there is one.
data Phase
  = -- | The program did not start, and the run is over: mistnet found no hdb,
    -- could not connect to it ('Nothing'), or a request before the start
    -- failed.
    NotStarted (Maybe Client) End
  | -- | The project is loaded, and the program has not started yet.
    BeforeStart Live
  | -- | The program stopped at this point.
    AtStop Live StopPoint
  | -- | No stop and no end within the stop timeout: the program runs.
    Running Live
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
-- and set the breakpoints. When the request has breakpoints, hdb verifies
-- none of them, and no stop at exceptions is set, keep the run before
-- 'startProgram' ('OutcomeNotStarted'); otherwise start the program and wait
-- for the first stop. When the start fails, the outcome is 'OutcomeEnd'.
-- When the action returns, the connection closes, and then the connector
-- cleans up.
withRun :: Connector -> RunRequest -> (Run -> [BreakpointStatus] -> Outcome -> IO a) -> IO a
withRun connect given action = do
  -- hdb names each module by a path that starts with its real current
  -- folder, and it compares paths as text. So take the symbolic links and
  -- the @..@ out of the project folder.
  root <- canonicalizePath (requestProjectRoot given)
  let req = given {requestProjectRoot = root}
      notStarted client end = do
        run <- newRun req (NotStarted client end)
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
            Left end -> notStarted (Just client) end
            Right (breakpoints, statuses) -> do
              let live = Live client breakpoints
              run <- newRun req (BeforeStart live)
              outcome <-
                if holdBeforeStart req statuses
                  then pure OutcomeNotStarted
                  else beginRun run live
              action run statuses outcome

-- | Keep the loaded project before 'startProgram' when the request has
-- breakpoints, hdb verified none of them, and no stop at exceptions is set.
holdBeforeStart :: RunRequest -> [BreakpointStatus] -> Bool
holdBeforeStart req statuses =
  not (null (requestBreakpoints req))
    && not (any statusVerified statuses)
    && requestExceptionStops req == NoExceptionStops

-- | Start the loaded program, and wait for the first stop or the end.
beginRun :: Run -> Live -> IO Outcome
beginRun run live =
  startProgram client >>= \case
    Left failure -> OutcomeEnd <$> failBeforeStart run client failure
    Right () -> do
      setPhase run (Running live)
      waitForStop client (requestStopTimeout (runRequest run)) >>= settle run live
  where
    client = liveClient live

newRun :: RunRequest -> Phase -> IO Run
newRun req phase = Run req <$> newIORef (RunState phase (requestExpressions req) 0 0 0)

-- | Start the program (before the first start) or let it go on from the stop,
-- and wait for the next stop or the end. While the program runs (after a
-- stop timeout), only wait again: hdb does nothing on @pause@.
stepRun :: Run -> Resume -> IO Outcome
stepRun run how =
  phaseOf run >>= \case
    BeforeStart live -> beginRun run live
    AtStop live point -> goOn (liveClient live) point seconds how >>= settle run live
    Running live -> waitForStop (liveClient live) seconds >>= settle run live
    NotStarted _ end -> pure (OutcomeEnd end)
    Over _ end -> pure (OutcomeEnd end)
  where
    seconds = requestStopTimeout (runRequest run)

-- | Evaluate the expressions in the top frame of the stop.
evaluateInRun :: Run -> [Text] -> IO EvaluateOutcome
evaluateInRun run expressions =
  phaseOf run >>= \case
    AtStop live point -> do
      values <- evaluateAt (liveClient live) point expressions
      EvaluatedAtStop values <$> endOf run
    BeforeStart _ -> pure EvaluateNotStarted
    Running _ -> pure EvaluateRunning
    NotStarted _ end -> pure (EvaluatedAtStop [] (Just end))
    Over _ end -> pure (EvaluatedAtStop [] (Just end))

-- | Replace all breakpoints at a stop or before the program starts. 'Just'
-- also replaces the expressions for later stops. The result is 'Nothing'
-- while the program runs: hdb does not answer @setBreakpoints@ then. A
-- failure ends the run.
setRunBreakpoints :: Run -> [BreakpointSpec] -> Maybe [Text] -> IO (Maybe (Either End [BreakpointStatus]))
setRunBreakpoints run specs expressions =
  phaseOf run >>= \case
    BeforeStart live -> replace live (failBeforeStart run)
    AtStop live _ -> replace live (endRun run)
    Running _ -> pure Nothing
    NotStarted _ end -> pure (Just (Left end))
    Over _ end -> pure (Just (Left end))
  where
    replace live onFailure =
      replaceBreakpoints (liveBreakpoints live) specs >>= \case
        Right statuses -> do
          traverse_ (setExpressions run) expressions
          pure (Just (Right statuses))
        Left failure -> Just . Left <$> onFailure (liveClient live) failure

-- | Each distinct error from a breakpoint condition since the last call.
newConditionErrors :: Run -> IO [Text]
newConditionErrors run = do
  phase <- statePhase <$> readIORef (runState run)
  case clientOf phase of
    Nothing -> pure []
    Just client -> do
      allErrors <- conditionErrors client
      seen <- stateConditionErrors <$> readIORef (runState run)
      modifyIORef' (runState run) (\s -> s {stateConditionErrors = length allErrors})
      pure (distinctConditionErrors (drop seen allErrors))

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
    AtStop live _ -> disconnect (liveClient live)
    -- 'endRun' has sent it.
    Over _ _ -> pure ()
    -- hdb does not answer while the program runs, while it loads the
    -- project, or after a compile error, and the program did not start in
    -- 'BeforeStart'. Stopping hdb ends the run.
    BeforeStart _ -> pure ()
    Running _ -> pure ()
    NotStarted _ _ -> pure ()
  newOutput run

-- | Where the program is now. Before the start and at a stop, the run needs
-- hdb: when the connection closed or the debug session ended since the last
-- step, the run is over.
phaseOf :: Run -> IO Phase
phaseOf run = do
  phase <- statePhase <$> readIORef (runState run)
  case phase of
    BeforeStart (Live client _) ->
      sessionOver client >>= \case
        Nothing -> pure phase
        Just err -> NotStarted (Just client) <$> failBeforeStart run client (ClientFailure err)
    AtStop (Live client _) _ ->
      sessionOver client >>= \case
        Nothing -> pure phase
        Just err -> Over client <$> endRun run client (ClientFailure err)
    NotStarted {} -> pure phase
    Running {} -> pure phase
    Over {} -> pure phase

-- | End a run that failed after the load and before 'startProgram'. Send no
-- @disconnect@: the program did not start.
failBeforeStart :: Run -> Client -> Failure -> IO End
failBeforeStart run client failure = do
  end <- endBeforeStart client failure
  setPhase run (NotStarted (Just client) end)
  pure end

-- | The run is over: end the debug session, and keep how the run ended. The
-- failure is what mistnet saw. 'endDebugSession' decides what it means.
endRun :: Run -> Client -> Failure -> IO End
endRun run client failure = do
  end <- endDebugSession client failure
  setPhase run (Over client end)
  pure end

-- | The end of the run, if it is over.
endOf :: Run -> IO (Maybe End)
endOf run =
  phaseOf run >>= \case
    NotStarted _ end -> pure (Just end)
    Over _ end -> pure (Just end)
    BeforeStart _ -> pure Nothing
    AtStop _ _ -> pure Nothing
    Running _ -> pure Nothing

clientOf :: Phase -> Maybe Client
clientOf = \case
  NotStarted client _ -> client
  BeforeStart live -> Just (liveClient live)
  AtStop live _ -> Just (liveClient live)
  Running live -> Just (liveClient live)
  Over client _ -> Just client

setPhase :: Run -> Phase -> IO ()
setPhase run phase = modifyIORef' (runState run) (\s -> s {statePhase = phase})

setExpressions :: Run -> [Text] -> IO ()
setExpressions run expressions = modifyIORef' (runState run) (\s -> s {stateExpressions = expressions})

-- | The outcome of a wait. It also keeps the new phase.
settle :: Run -> Live -> Wait -> IO Outcome
settle run live waited = case waited of
  Stopped point -> do
    expressions <- stateExpressions <$> readIORef (runState run)
    stop <- lookAt client point expressions
    stops <- (+ 1) . stateStops <$> readIORef (runState run)
    modifyIORef' (runState run) (\s -> s {statePhase = AtStop live point, stateStops = stops})
    maybe (OutcomeStop stops stop) (OutcomeLastStop stops stop) <$> endOf run
  StillRunning seconds -> do
    setPhase run (Running live)
    pure (OutcomeRunning seconds)
  NoStop failure -> OutcomeEnd <$> endRun run client failure
  where
    client = liveClient live
