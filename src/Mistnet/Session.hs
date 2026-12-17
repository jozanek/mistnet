{-# LANGUAGE LambdaCase #-}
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
  , Exit (..)
  , Answer (..)
  , Outcome (..)
  , Resume (..)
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
import Control.Monad (void, when)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Foldable (traverse_)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Dap.Client (Client, Seconds, disconnect)
import Mistnet.Dap.Message (stoppedThreadId)
import Mistnet.Snapshot
import System.Timeout (timeout)

-- | The sessions of one MCP server.
data Sessions = Sessions
  { sessionsIdle :: Seconds
  -- ^ A session ends after this time without a call.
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

data Command = Step Resume | Evaluate [Text] | Breakpoints [BreakpointSpec] | Finish

-- | How a session ended.
data Exit
  = -- | The program finished, or a call ended the session.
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
newSessions idle = Sessions idle <$> newMVar Nothing

-- | End the open session, if there is one. hdb has stopped when this
-- returns.
closeSessions :: Sessions -> IO ()
closeSessions sessions = modifyMVar_ (sessionsLast sessions) $ \old -> do
  traverse_ stopSession old
  pure Nothing

-- | Start a session: load the project, set the breakpoints, and run the
-- program to its first stop. An open session ends first. The request gives
-- the stop timeout for each wait. Its expressions are evaluated at each
-- stop; its stop limit does not count.
startSession :: Sessions -> SnapshotRequest -> IO Reply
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
      try (unmask (runSession (sessionsIdle sessions) req mailbox first))
        >>= atomically . putTMVar exit . either exitOnException id
    let session = Session thread mailbox exit
    pure (Just session, (session, first))
  -- The MCP client can cancel the call during the wait. Then stop the
  -- session: no later call would use it.
  answer <- atomically (orExit session (takeTMVar first)) `onException` stopSession session
  pure (either failedStart id answer)
  where
    failedStart exit = Reply (requestProjectRoot req) (Started [] (OutcomeEnd (EndFailed (why exit))) "")
    why (ExitFailed problem) = "the session failed before its first stop: " <> problem
    why _ = "the session stopped before its first stop"

-- | The exit of a session thread that ended with an exception. An exception
-- from another thread ends the session on purpose: 'stopSession', or a
-- signal.
exitOnException :: SomeException -> Exit
exitOnException e
  | Just (_ :: SomeAsyncException) <- fromException e = ExitEnded
  | otherwise = ExitFailed (T.takeWhile (/= '\n') (T.pack (displayException e)))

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
  (exit, lastReply) <- withConnection given noConnection run
  traverse_ (\(replyVar, reply) -> atomically (putTMVar replyVar reply)) lastReply
  pure exit
  where
    noConnection req failure =
      pure (ExitEnded, Just (first, Reply (requestProjectRoot req) (Started [] (OutcomeEnd failure) "")))

    run req client =
      setUp client req >>= \case
        -- No disconnect: the program did not start, and after a failed load
        -- hdb does not answer it.
        Left failure -> do
          failure' <- withHdbOutput client failure
          output <- programOutput client
          lastAnswer first (Started [] (OutcomeEnd failure') output)
        Right (statuses, paths) -> wait >>= answer (State Nothing 0 0 paths) first (Started statuses)
      where
        wait = waitForStop client (requestStopTimeout req)
        send replyVar = atomically . putTMVar replyVar . Reply (requestProjectRoot req)
        lastAnswer replyVar final = pure (ExitEnded, Just (replyVar, Reply (requestProjectRoot req) final))

        -- End the session. Its last answer has the output since the last
        -- answer.
        endWith state replyVar toAnswer = do
          (output, _) <- newOutput client state
          finish client state
          lastAnswer replyVar (toAnswer output)

        -- Answer with what happened after a start or a step. Then wait for
        -- the next call, or end the session.
        answer state replyVar toAnswer waited = do
          (outcome, state') <- settle client req state waited
          case outcome of
            OutcomeEnd _ -> endWith state' replyVar (toAnswer outcome)
            _ -> do
              (output, state'') <- newOutput client state'
              send replyVar (toAnswer outcome output)
              loop state''

        -- Wait for the next call. Without a stop, only a step and the end
        -- of the session work.
        loop state =
          timeout (idle * 1000000) (atomically (takeTMVar mailbox)) >>= \case
            Nothing -> finish client state >> pure (ExitIdle idle, Nothing)
            Just (command, replyVar) -> case (command, stateThread state) of
              (Finish, _) -> endWith state replyVar EndedOnRequest
              (Step how, Just thread) ->
                resume client (requestStopTimeout req) how thread >>= answer state replyVar Moved
              (Step _, Nothing) -> wait >>= answer state replyVar Moved
              (_, Nothing) -> send replyVar ProgramRuns >> loop state
              (Evaluate expressions, Just thread) -> do
                evaluateAtStop client thread expressions >>= send replyVar . Evaluated
                loop state
              (Breakpoints specs, Just _) ->
                replaceBreakpoints client req (statePaths state) specs >>= \case
                  Right (statuses, paths) -> do
                    send replyVar (BreakpointsSet statuses)
                    loop state {statePaths = paths}
                  Left failure -> endWith state replyVar (Moved (OutcomeEnd failure))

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
  WaitFailed failure -> pure (OutcomeEnd failure, state)

-- | The program output since the last answer.
newOutput :: Client -> State -> IO (Text, State)
newOutput client state = do
  output <- programOutput client
  pure (T.drop (stateShown state) output, state {stateShown = T.length output})

-- | Send @disconnect@, unless the program runs: hdb does not answer then.
-- The cleanup of 'withConnection' stops hdb after this.
finish :: Client -> State -> IO ()
finish client state = when (isJust (stateThread state)) (disconnect client)
