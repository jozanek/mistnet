{-# LANGUAGE OverloadedStrings #-}

-- | The types of a debug run ("Mistnet.Run"): what a run takes, and what it
-- gives. Also the functions that turn hdb's answers at a stop into these
-- types. Their comments give hdb's rules.
--
-- A failure is a value ('Failure'), not a sentence. "Mistnet.Render" writes
-- all text.
module Mistnet.Run.Types
  ( -- * What a run takes
    RunRequest (..)
  , BreakpointSpec (..)
  , ExceptionStops (..)
  , Seconds
  , defaultRequest
  , breakpointAt

    -- * What a run gives
  , BreakpointStatus (..)
  , BreakpointAnswer (..)
  , PathHint (..)
  , statusVerified
  , Outcome (..)
  , Stop (..)
  , End (..)
  , runFailed
  , Frame (..)
  , Local (..)
  , Evaluation (..)
  , ExceptionInfo (..)

    -- * How a run fails
  , Failure (..)
  , ClientError (..)
  , CloseReason (..)
  , ConnectError (..)

    -- * How the program goes on
  , Resume (..)

    -- * hdb's answers in mistnet's types
  , fromStackFrame
  , fromVariable
  , fromEvaluateResult
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Dap.Client (ClientError (..), CloseReason (..), ConnectError (..), Seconds)
import Mistnet.Dap.Message (ExceptionInfo (..))
import Mistnet.Dap.Message qualified as Dap

-- | What a run needs to start. A snapshot adds its stop limit
-- ("Mistnet.Snapshot"). A session has no stop limit.
data RunRequest = RunRequest
  { requestProjectRoot :: FilePath
  -- ^ The absolute path of the project folder.
  , requestEntryFile :: FilePath
  -- ^ The file with @main@, relative to the project folder.
  , requestArgs :: [Text]
  , requestBreakpoints :: [BreakpointSpec]
  , requestExceptionStops :: ExceptionStops
  , requestExpressions :: [Text]
  -- ^ mistnet evaluates them at each stop, in the top stack frame.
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

-- | A request with no breakpoints and the default timeouts.
defaultRequest :: FilePath -> FilePath -> RunRequest
defaultRequest root entry =
  RunRequest
    { requestProjectRoot = root
    , requestEntryFile = entry
    , requestArgs = []
    , requestBreakpoints = []
    , requestExceptionStops = NoExceptionStops
    , requestExpressions = []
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
  | -- | The program stopped, and then the run ended while mistnet looked at
    -- the stop. The run is over. The stop has the data that mistnet got.
    OutcomeLastStop Int Stop End
  | -- | No stop and no end within the stop timeout. The program still runs.
    OutcomeRunning Seconds
  | -- | The program ended, or the run failed. The run is over.
    OutcomeEnd End
  deriving (Eq, Show)

-- | A breakpoint, and hdb's answer for it.
data BreakpointStatus = BreakpointStatus
  { statusSpec :: BreakpointSpec
  , statusAnswer :: BreakpointAnswer
  }
  deriving (Eq, Show)

data BreakpointAnswer
  = -- | hdb verified the breakpoint. The line is where hdb put it, if hdb
    -- sent one.
    Verified (Maybe Int)
  | -- | hdb verified the breakpoint, but it does not stop the program. hdb
    -- keeps one breakpoint for each place where it can stop: at this place, it
    -- keeps the later breakpoint in this field.
    Replaced BreakpointSpec
  | -- | hdb did not verify the breakpoint, and said why. The text is hdb's
    -- message.
    NotVerified Text
  | -- | hdb did not verify the breakpoint, and gave no message: it cannot
    -- stop at this line. The hint is there when the reason may be that hdb
    -- knows the file by another path.
    CannotStop (Maybe PathHint)
  | -- | hdb sent no answer for this breakpoint.
    NoAnswer
  | -- | hdb did not verify the breakpoint, and gave no message. The
    -- breakpoint has a skip and a condition, and hdb 0.15.0.0 ignores such a
    -- breakpoint at each line.
    SkipWithCondition
  deriving (Eq, Show)

-- | What to try for a file outside the project folder, when hdb may know
-- the file by another path. hdb compares the paths as text (hdb issue
-- #422), and it knows a module by the path that the project gives it.
data PathHint
  = -- | The user wrote a relative path: try its absolute path.
    TryAbsolutePath
  | -- | The user wrote an absolute path: try the path as @cabal.project@
    -- writes the package, for example @../lib/src/Lib.hs@.
    TryCabalProjectPath
  deriving (Eq, Show)

-- | hdb verified the breakpoint, and it can stop the program.
statusVerified :: BreakpointStatus -> Bool
statusVerified status = case statusAnswer status of
  Verified _ -> True
  _ -> False

data Stop = Stop
  { stopReason :: Text
  , stopException :: Maybe ExceptionInfo
  , stopFrames :: [Frame]
  -- ^ The stack, top frame first.
  , stopLocals :: [Local]
  , stopValues :: [(Text, Evaluation)]
  -- ^ Each expression of the request, and its result.
  , stopProblems :: [Failure]
  -- ^ Why mistnet could not get a part of this stop. Only 'ClientFailure'
  -- or 'UnreadableReply'.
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
  = -- | mistnet got no result. Only 'ClientFailure' or 'UnreadableReply'.
    CouldNotEvaluate Failure
  | -- | The evaluation threw an exception. The text describes it.
    Threw Text
  | -- | A value, and its type.
    Typed Text Text
  | -- | A result without a type: a GHC error, another abort, or no result.
    Untyped Text
  deriving (Eq, Show)

-- | How a run ended by itself: the program ended, or the run failed. A
-- snapshot also ends a run at its stop limit or after a stop timeout
-- ("Mistnet.Snapshot"), and a session on a call or after the idle time.
data End
  = -- | The program finished: @main@ returned.
    EndFinished
  | -- | An exception that nobody caught ended the program. hdb writes it to
    -- the program output. @exitWith@ also ends a program in this way, with
    -- each exit code, and hdb does not send that code.
    EndThrew
  | -- | hdb could not load the project. The text is hdb's output, or the
    -- output of the failed @cabal@ command.
    EndLoadFailed Text
  | -- | hdb ended the debug session, but the program did not end. The text is
    -- the last message of hdb, or empty when hdb sent none. In hdb 0.15.0.0,
    -- the last message says why.
    EndAborted Text
  | EndFailed Failure
  deriving (Eq, Show)

-- | mistnet could not load the project, or it could not run the program.
runFailed :: End -> Bool
runFailed EndFinished = False
runFailed EndThrew = False
runFailed (EndLoadFailed _) = True
runFailed (EndAborted _) = True
runFailed (EndFailed _) = True

-- | Why mistnet could not start or go on with a run, or could not get a
-- part of a stop. A text in it comes from hdb, from an exception or from a
-- decoder (aeson's or mistnet's own).
data Failure
  = -- | No hdb at the given path, or on PATH ('Nothing').
    NoHdb (Maybe FilePath)
  | -- | mistnet could not connect to hdb.
    NoConnection ConnectError
  | -- | hdb did not finish loading the project within this time.
    LoadTimeout Seconds
  | -- | A request to hdb, or a wait for an event, failed.
    ClientFailure ClientError
  | -- | mistnet cannot read the reply to the command. The text says why.
    UnreadableReply Text Text
  | -- | mistnet cannot read a @stopped@ event. The text says why.
    UnreadableStoppedEvent Text
  | -- | A @stopped@ event without a thread ID. mistnet needs the thread to
    -- look at the stop and to go on.
    NoThread
  deriving (Eq, Show)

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
-- reply from hdb becomes 'CouldNotEvaluate' in "Mistnet.Run".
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
