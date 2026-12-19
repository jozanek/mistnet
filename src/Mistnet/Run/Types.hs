{-# LANGUAGE OverloadedStrings #-}

-- | The types of a debug run ("Mistnet.Run"): what a run takes, and what it
-- gives. Also the functions that turn hdb's answers at a stop into these
-- types. Their comments give hdb's rules.
module Mistnet.Run.Types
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

    -- * How the program goes on
  , Resume (..)

    -- * hdb's answers in mistnet's types
  , fromStackFrame
  , fromVariable
  , fromEvaluateResult
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Dap.Client (Seconds)
import Mistnet.Dap.Message (ExceptionInfo (..))
import Mistnet.Dap.Message qualified as Dap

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
