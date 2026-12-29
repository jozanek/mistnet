{-# LANGUAGE LambdaCase #-}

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
  , newSessionsWith
  , closeSessions
  , Reply (..)
  , Exit (..)
  , Answer (..)
  , startSession
  , stepSession
  , evaluateInSession
  , setSessionBreakpoints
  , endSession
  ) where

import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread)
import Control.Concurrent.MVar (MVar, modifyMVarMasked, modifyMVar_, newMVar, withMVar)
import Control.Concurrent.STM
import Control.Exception (SomeAsyncException, SomeException, displayException, fromException, onException, try)
import Control.Monad (void)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Run
import Mistnet.Run.Types
import System.Timeout (timeout)

-- | The sessions of one MCP server.
data Sessions = Sessions
  { sessionsIdle :: Seconds
  -- ^ A session ends after this time without a call.
  , sessionsConnector :: Connector
  -- ^ Where each session connects to.
  , sessionsLast :: MVar (Maybe Session)
  -- ^ The last session that started. It can be over. A call to the session
  -- holds the 'MVar' until it has its answer, so the calls run one at a
  -- time.
  }

-- | A session thread, its mailbox, and its exit. The exit is there when the
-- thread has stopped hdb.
data Session = Session
  { sessionThread :: ThreadId
  , sessionMailbox :: TMVar (Command, TMVar Reply)
  , sessionExit :: TMVar Exit
  }

data Command = Step Resume | Evaluate [Text] | Breakpoints [BreakpointSpec] (Maybe [Text]) | Finish

-- | How a session ended.
data Exit
  = -- | The run ended, or a call ended the session.
    ExitEnded
  | -- | No call came within this idle time.
    ExitIdle Seconds
  | -- | The session thread failed with this exception.
    ExitFailed Text
  deriving (Eq, Show)

-- | The answer to a call.
data Reply
  = -- | The answer of a session, with its project folder.
    Reply FilePath Answer
  | -- | No session is open. The exit says how the last session ended. It is
    -- 'ExitEnded' when no session has started yet.
    NoSession Exit
  deriving (Eq, Show)

-- | The condition errors and the program output in an answer are those since
-- the last answer.
data Answer
  = Started [BreakpointStatus] Outcome [Text] Text
  | -- | The session thread ended before its first answer. The exit says
    -- why. It is never 'ExitIdle': the idle time starts after the first
    -- answer.
    StartFailed Exit
  | Moved Outcome [Text] Text
  | Evaluated [(Text, Evaluation)]
  | -- | The run ended during an evaluation, and the session is over. The
    -- values are what mistnet got.
    EvaluatedLast [(Text, Evaluation)] End Text
  | BreakpointsSet [BreakpointStatus]
  | -- | Breakpoints replaced before the program started.
    BreakpointsSetBeforeStart [BreakpointStatus]
  | -- | The call needs a stop, and the program has not started yet.
    ProgramNotStarted
  | -- | The call needs a stop, but the program runs.
    ProgramRuns
  | EndedOnRequest [Text] Text
  deriving (Eq, Show)

newSessions :: Seconds -> IO Sessions
newSessions = newSessionsWith hdbConnector

-- | 'newSessions' with another connector.
newSessionsWith :: Connector -> Seconds -> IO Sessions
newSessionsWith connector idle = Sessions idle connector <$> newMVar Nothing

-- | End the open session, if there is one. hdb has stopped when this
-- returns.
closeSessions :: Sessions -> IO ()
closeSessions sessions = modifyMVar_ (sessionsLast sessions) $ \old -> do
  traverse_ stopSession old
  pure Nothing

-- | Start a session: load the project, set the breakpoints, and run the
-- program to its first stop. When the request has breakpoints, hdb verifies
-- none of them, and no stop at exceptions is set, the session waits before
-- the program starts. An open session ends first. The request gives the
-- stop timeout for each wait, and the expressions to evaluate at each stop.
startSession :: Sessions -> RunRequest -> IO Reply
startSession sessions req = do
  -- The new session becomes the last session before the wait for its first
  -- answer, and no exception can come between the two steps. So a later
  -- call can always reach the session and stop it.
  (session, first) <- modifyMVarMasked (sessionsLast sessions) $ \old -> do
    traverse_ stopSession old
    mailbox <- newEmptyTMVarIO
    exit <- newEmptyTMVarIO
    first <- newEmptyTMVarIO
    thread <- forkIOWithUnmask $ \unmask ->
      try (unmask (runSession (sessionsConnector sessions) (sessionsIdle sessions) req mailbox first))
        >>= atomically . putTMVar exit . either exitOnException id
    let session = Session thread mailbox exit
    pure (Just session, (session, first))
  -- The MCP client can cancel the call during the wait. Then stop the
  -- session: no later call would use it.
  answer <- atomically (orExit session (takeTMVar first)) `onException` stopSession session
  pure (either (Reply (requestProjectRoot req) . StartFailed) id answer)

-- | The exit of a session thread that ended with an exception. An exception
-- from another thread ends the session on purpose: 'stopSession', or a
-- signal.
exitOnException :: SomeException -> Exit
exitOnException e
  | Just (_ :: SomeAsyncException) <- fromException e = ExitEnded
  | otherwise = ExitFailed (T.takeWhile (/= '\n') (T.pack (displayException e)))

-- | Start the program (before the first start) or let it go on from the
-- stop. If the program runs (after a stop timeout), wait again.
stepSession :: Sessions -> Resume -> IO Reply
stepSession sessions how = call sessions (Step how)

-- | Evaluate the expressions at the stop.
evaluateInSession :: Sessions -> [Text] -> IO Reply
evaluateInSession sessions expressions = call sessions (Evaluate expressions)

-- | Replace all breakpoints at a stop or before the program starts. 'Just'
-- also replaces the expressions for later stops.
setSessionBreakpoints :: Sessions -> [BreakpointSpec] -> Maybe [Text] -> IO Reply
setSessionBreakpoints sessions specs expressions = call sessions (Breakpoints specs expressions)

-- | End the session, and stop hdb.
endSession :: Sessions -> IO Reply
endSession sessions = call sessions Finish

-- | Send a command to the last session, and wait for its answer.
call :: Sessions -> Command -> IO Reply
call sessions command = withMVar (sessionsLast sessions) $ \case
  Nothing -> pure (NoSession ExitEnded)
  Just session -> do
    replyVar <- newEmptyTMVarIO
    let orOver = ExceptT . atomically . orExit session
    reply <- runExceptT $ do
      orOver (putTMVar (sessionMailbox session) (command, replyVar))
      orOver (takeTMVar replyVar)
    pure (either NoSession id reply)

-- | Run the transaction. If it has to wait and the session is over, give
-- the exit of the session.
orExit :: Session -> STM a -> STM (Either Exit a)
orExit session action = (Right <$> action) `orElse` (Left <$> readTMVar (sessionExit session))

-- | End the session, and wait until its thread has stopped hdb. The
-- exception reaches the thread in every state, also while it loads the
-- project or waits for a stop. Its cleanup stops hdb.
stopSession :: Session -> IO ()
stopSession session = do
  killThread (sessionThread session)
  atomically (void (readTMVar (sessionExit session)))

-- | The session thread. An answer that ends the session goes out after hdb
-- has stopped.
runSession :: Connector -> Seconds -> RunRequest -> TMVar (Command, TMVar Reply) -> TMVar Reply -> IO Exit
runSession connector idle req mailbox first = do
  (exit, lastReply) <- withRun connector req $ \run statuses outcome -> answer run first (Started statuses) outcome
  traverse_ (\(replyVar, reply) -> atomically (putTMVar replyVar reply)) lastReply
  pure exit
  where
    -- Answer with what happened after a start or a step. Then wait for the
    -- next call, or end the session.
    answer run replyVar toAnswer outcome = case outcome of
      OutcomeStop _ _ -> goOn True
      OutcomeNotStarted -> goOn False
      OutcomeRunning _ -> goOn True
      OutcomeLastStop {} -> end
      OutcomeEnd _ -> end
      where
        end = endWith run replyVar (toAnswer outcome)
        goOn started = do
          errors <- newConditionErrors run
          output <- newOutput run
          send run replyVar (toAnswer outcome errors output)
          loop run started

    -- End the session. Its last answer has the condition errors and the
    -- output since the last answer.
    endWith run replyVar toAnswer = do
      output <- finishRun run
      errors <- newConditionErrors run
      pure (ExitEnded, Just (replyVar, Reply (runRoot run) (toAnswer errors output)))

    send run replyVar = atomically . putTMVar replyVar . Reply (runRoot run)

    -- Wait for the next call. Before the program starts, breakpoint changes
    -- also work. While the program runs, only a step and the end work.
    loop run started =
      timeout (idle * 1000000) (atomically (takeTMVar mailbox)) >>= \case
        Nothing -> finishRun run >> pure (ExitIdle idle, Nothing)
        Just (command, replyVar) -> case command of
          Finish -> endWith run replyVar EndedOnRequest
          Step how -> stepRun run how >>= answer run replyVar Moved
          Evaluate expressions ->
            evaluateInRun run expressions >>= \case
              EvaluatedAtStop values Nothing -> send run replyVar (Evaluated values) >> loop run started
              EvaluatedAtStop values (Just end) -> endWith run replyVar (const (EvaluatedLast values end))
              EvaluateNotStarted -> send run replyVar ProgramNotStarted >> loop run started
              EvaluateRunning -> send run replyVar ProgramRuns >> loop run started
          Breakpoints specs expressions ->
            setRunBreakpoints run specs expressions >>= \case
              Just (Right statuses) ->
                send run replyVar ((if started then BreakpointsSet else BreakpointsSetBeforeStart) statuses)
                  >> loop run started
              Just (Left end) -> endWith run replyVar (Moved (OutcomeEnd end))
              Nothing -> send run replyVar ProgramRuns >> loop run started
