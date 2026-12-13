{-# LANGUAGE OverloadedStrings #-}

-- | A debug session with state. A session loads the project once. Then the
-- agent lets the program go on, evaluates expressions and changes the
-- breakpoints at each stop, until the session ends.
--
-- Each session runs in a thread of its own. That thread holds hdb, and its
-- cleanup code stops hdb: at the end of the session, after the idle time,
-- after a failure, and on a signal ("Mistnet.Signals"). The calls reach the
-- thread through a mailbox. There is one session at a time: a new start
-- ends the old session.
module Mistnet.Session
  ( Sessions
  , newSessions
  , closeSessions
  , Reply (..)
  , Answer (..)
  , Outcome (..)
  , Resume (..)
  , startSession
  , stepSession
  , evaluateInSession
  , setSessionBreakpoints
  , endSession
  ) where

import Control.Concurrent (forkFinally)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar)
import Control.Concurrent.STM
import Control.Monad (void, when)
import Data.Either (fromRight)
import Data.Foldable (traverse_)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Dap.Client (Client, Seconds)
import Mistnet.Dap.Message (stoppedThreadId)
import Mistnet.Snapshot
import System.Timeout (timeout)

-- | The sessions of one MCP server.
data Sessions = Sessions
  { sessionsIdle :: Seconds
  -- ^ A session ends after this time without a call.
  , sessionsSlot :: MVar Slot
  }

data Slot
  = -- | No session. 'Just' the idle time, if the last session ended because
    -- of it.
    Empty (Maybe Seconds)
  | Open Session

-- | The mailbox of a session thread, and the sign that it has stopped hdb.
data Session = Session
  { sessionMailbox :: TMVar (Command, TMVar Reply)
  , sessionDone :: TMVar Exit
  }

data Command = Step Resume | Evaluate [Text] | Breakpoints [BreakpointSpec] | Finish

-- | Why a session thread ended.
data Exit = ExitIdle | ExitOther

-- | The answer to a call.
data Reply
  = -- | The answer of a session, with its project folder.
    Reply FilePath Answer
  | -- | No session is open. 'Just' the idle time, if the last session ended
    -- because of it.
    NoSession (Maybe Seconds)
  deriving (Eq, Show)

-- | The program output in an answer is the output since the last answer.
data Answer
  = Started [BreakpointStatus] Outcome Text
  | Moved Outcome Text
  | Evaluated [(Text, Either Text EvaluateResult)]
  | BreakpointsSet [BreakpointStatus]
  | -- | The call needs a stop, but the program runs.
    ProgramRuns
  | EndedOnRequest Text
  deriving (Eq, Show)

-- | What happened after a start or a step.
data Outcome
  = -- | The program stopped. The number counts the stops of the session.
    OutcomeStop Int Stop
  | -- | No stop and no end within the stop timeout. The program still runs.
    OutcomeRunning Seconds
  | -- | The program finished, or the session failed. The session is over.
    OutcomeEnd End
  deriving (Eq, Show)

newSessions :: Seconds -> IO Sessions
newSessions idle = Sessions idle <$> newMVar (Empty Nothing)

-- | End the open session, if there is one. hdb has stopped when this
-- returns.
closeSessions :: Sessions -> IO ()
closeSessions sessions = modifyMVar_ (sessionsSlot sessions) $ \slot -> do
  stopSession slot
  pure (Empty Nothing)

-- | Start a session: load the project, set the breakpoints, and run the
-- program to its first stop. An open session ends first. The request gives
-- the stop timeout for each wait. Its expressions are evaluated at each
-- stop; its stop limit does not count.
startSession :: Sessions -> SnapshotRequest -> IO Reply
startSession sessions req = modifyMVar (sessionsSlot sessions) $ \slot -> do
  stopSession slot
  mailbox <- newEmptyTMVarIO
  done <- newEmptyTMVarIO
  first <- newEmptyTMVarIO
  _ <-
    forkFinally
      (runSession (sessionsIdle sessions) req mailbox first)
      (atomically . putTMVar done . fromRight ExitOther)
  answer <- atomically ((Right <$> takeTMVar first) `orElse` (Left <$> readTMVar done))
  pure $ case answer of
    Right reply -> (Open (Session mailbox done), reply)
    Left _ ->
      ( Empty Nothing
      , Reply
          (requestProjectRoot req)
          (Started [] (OutcomeEnd (EndFailed "the session stopped before its first stop")) "")
      )

-- | Let the program go on from the stop. If the program runs (after a stop
-- timeout), wait again.
stepSession :: Sessions -> Resume -> IO Reply
stepSession sessions how = call sessions (Step how)

-- | Evaluate the expressions at the stop.
evaluateInSession :: Sessions -> [Text] -> IO Reply
evaluateInSession sessions expressions = call sessions (Evaluate expressions)

-- | Replace all breakpoints at the stop.
setSessionBreakpoints :: Sessions -> [BreakpointSpec] -> IO Reply
setSessionBreakpoints sessions specs = call sessions (Breakpoints specs)

-- | End the session, and stop hdb.
endSession :: Sessions -> IO Reply
endSession sessions = call sessions Finish

-- | Send a command to the open session, and wait for its answer. If the
-- session thread has ended, the slot becomes empty.
call :: Sessions -> Command -> IO Reply
call sessions command = modifyMVar (sessionsSlot sessions) $ \slot -> case slot of
  Empty idle -> pure (slot, NoSession idle)
  Open session -> do
    replyVar <- newEmptyTMVarIO
    answer <-
      atomically $
        (Left <$> readTMVar (sessionDone session))
          `orElse` (putTMVar (sessionMailbox session) (command, replyVar) >> pure (Right ()))
    case answer of
      Left exit -> pure (closed exit, NoSession (idleOf exit))
      Right () -> do
        reply <-
          atomically $
            (Right <$> takeTMVar replyVar) `orElse` (Left <$> readTMVar (sessionDone session))
        pure $ case (command, reply) of
          (Finish, Right r) -> (Empty Nothing, r)
          (_, Right r) -> (slot, r)
          (_, Left exit) -> (closed exit, NoSession (idleOf exit))
  where
    closed exit = Empty (idleOf exit)
    idleOf ExitIdle = Just (sessionsIdle sessions)
    idleOf ExitOther = Nothing

-- | End the session of the slot, if there is one, and wait until its thread
-- has stopped hdb.
stopSession :: Slot -> IO ()
stopSession (Empty _) = pure ()
stopSession (Open session) = do
  replyVar <- newEmptyTMVarIO
  atomically $
    void (readTMVar (sessionDone session))
      `orElse` putTMVar (sessionMailbox session) (Finish, replyVar)
  atomically (void (readTMVar (sessionDone session)))

-- | The state of a session thread.
data State = State
  { stateThread :: Maybe Int
  -- ^ 'Just' the thread of the stop. 'Nothing' while the program runs.
  , stateStops :: Int
  , stateShown :: Int
  -- ^ The length of the program output in the answers so far.
  , statePaths :: [FilePath]
  -- ^ The paths of the files where hdb has breakpoints.
  }

-- | The session thread. An answer that ends the session goes out after hdb
-- has stopped.
runSession :: Seconds -> SnapshotRequest -> TMVar (Command, TMVar Reply) -> TMVar Reply -> IO Exit
runSession idle given mailbox first = do
  (exit, final) <- withConnection given failed run
  traverse_ (\(var, reply) -> atomically (putTMVar var reply)) final
  pure exit
  where
    failed req end = pure (ExitOther, Just (first, Reply (requestProjectRoot req) (Started [] (OutcomeEnd end) "")))
    run req client = do
      let root = requestProjectRoot req
      configured <- setUp client req
      case configured of
        Left end -> do
          end' <- withHdbOutput client end
          output <- programOutput client
          disconnect client
          pure (ExitOther, Just (first, Reply root (Started [] (OutcomeEnd end') output)))
        Right (statuses, paths) -> do
          waited <- waitForStop client (requestStopTimeout req)
          answer client req (State Nothing 0 0 paths) first (Started statuses) waited

    -- Turn what happened into an answer. Go on, or end the session.
    answer client req state replyVar toAnswer waited = do
      (outcome, state') <- settle client req state waited
      (output, state'') <- newOutput client state'
      let reply = Reply (requestProjectRoot req) (toAnswer outcome output)
      case outcome of
        OutcomeEnd _ -> do
          finish client state''
          pure (ExitOther, Just (replyVar, reply))
        _ -> do
          atomically (putTMVar replyVar reply)
          loop client req state''

    loop client req state = do
      next <- timeout (idle * 1000000) (atomically (takeTMVar mailbox))
      case next of
        Nothing -> do
          finish client state
          pure (ExitIdle, Nothing)
        Just (command, replyVar) -> do
          let reply = atomically . putTMVar replyVar . Reply (requestProjectRoot req)
          case command of
            Finish -> do
              (output, _) <- newOutput client state
              finish client state
              pure (ExitOther, Just (replyVar, Reply (requestProjectRoot req) (EndedOnRequest output)))
            Step how -> do
              waited <- case stateThread state of
                Just thread -> resume client (requestStopTimeout req) how thread
                Nothing -> waitForStop client (requestStopTimeout req)
              answer client req state replyVar Moved waited
            Evaluate expressions -> case stateThread state of
              Nothing -> reply ProgramRuns >> loop client req state
              Just thread -> do
                values <- evaluateAtStop client thread expressions
                reply (Evaluated values)
                loop client req state
            Breakpoints specs -> case stateThread state of
              Nothing -> reply ProgramRuns >> loop client req state
              Just _ -> do
                replaced <- replaceBreakpoints client req (statePaths state) specs
                case replaced of
                  Right (statuses, paths) -> do
                    reply (BreakpointsSet statuses)
                    loop client req state {statePaths = paths}
                  Left end -> do
                    (output, state') <- newOutput client state
                    finish client state'
                    pure (ExitOther, Just (replyVar, Reply (requestProjectRoot req) (Moved (OutcomeEnd end) output)))

-- | The outcome of a wait, and the new state.
settle :: Client -> SnapshotRequest -> State -> Wait -> IO (Outcome, State)
settle client req state waited = case waited of
  Stopped body -> case stoppedThreadId body of
    Nothing ->
      pure (OutcomeEnd (EndFailed "hdb did not say which thread stopped, so mistnet cannot go on"), state)
    Just thread -> do
      stop <- inspectStop client req body
      let n = stateStops state + 1
      pure (OutcomeStop n stop, state {stateThread = Just thread, stateStops = n})
  Finished code -> pure (OutcomeEnd (EndFinished code), state)
  WaitFailed (EndTimeout seconds) -> pure (OutcomeRunning seconds, state {stateThread = Nothing})
  WaitFailed end -> do
    end' <- withHdbOutput client end
    pure (OutcomeEnd end', state)

-- | The program output since the last answer.
newOutput :: Client -> State -> IO (Text, State)
newOutput client state = do
  output <- programOutput client
  pure (T.drop (stateShown state) output, state {stateShown = T.length output})

-- | Send @disconnect@, unless the program runs: hdb does not answer then.
-- The cleanup of 'withConnection' stops hdb after this.
finish :: Client -> State -> IO ()
finish client state = when (isJust (stateThread state)) (disconnect client)
