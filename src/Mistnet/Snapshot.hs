{-# LANGUAGE OverloadedStrings #-}

-- | The one-shot snapshot: run a program under hdb, stop at breakpoints,
-- collect the stack, the local variables and the values of expressions, and
-- end the session.
module Mistnet.Snapshot
  ( -- * Request
    SnapshotRequest (..)
  , BreakpointSpec (..)
  , ExceptionStops (..)
  , Seconds
  , defaultRequest
  , breakpointAt

    -- * Result
  , SnapshotResult (..)
  , BreakpointStatus (..)
  , Stop (..)
  , End (..)
  , isFailure
  , Frame (..)
  , Local (..)
  , Evaluation (..)
  , ExceptionInfo (..)

    -- * Running
  , runSnapshot

    -- * Parts of a session, also for "Mistnet.Session"
  , withConnection
  , setUp
  , Wait (..)
  , waitForStop
  , inspectStop
  , Resume (..)
  , resume
  , evaluateAtStop
  , replaceBreakpoints
  , programOutput
  , withHdbOutput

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

data SnapshotResult = SnapshotResult
  { resultProjectRoot :: FilePath
  , resultBreakpoints :: [BreakpointStatus]
  , resultStops :: [Stop]
  , resultOutput :: Text
  -- ^ What the program wrote to stdout and stderr.
  , resultEnd :: End
  }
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
  | -- | mistnet ended the session after the last stop that was asked for.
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

-- | Run one snapshot. hdb stops at the end, also after an exception or a
-- signal ('stopOnSignal').
runSnapshot :: SnapshotRequest -> IO SnapshotResult
runSnapshot given = withConnection given failed runSession
  where
    failed req end = pure (SnapshotResult (requestProjectRoot req) [] [] "" end)

-- | Find hdb, start it in the project folder, connect to it, and run the
-- action. The action gets the request with the real path of the project
-- folder. Without hdb or without a connection, @failed@ runs instead, with
-- the reason. hdb stops at the end, also after an exception or a signal
-- ('stopOnSignal').
withConnection ::
  SnapshotRequest ->
  (SnapshotRequest -> End -> IO a) ->
  (SnapshotRequest -> Client -> IO a) ->
  IO a
withConnection given failed action = stopOnSignal $ do
  -- hdb names each module by a path that starts with its real current
  -- folder, and it compares paths as text. So take the symbolic links and
  -- the @..@ out of the project folder.
  root <- canonicalizePath (requestProjectRoot given)
  let req = given {requestProjectRoot = root}
  found <- findHdb (requestHdb req)
  case found of
    Left problem -> failed req (EndFailed problem)
    Right hdb ->
      withSystemTempDirectory "mistnet" $ \tmp ->
        bracket (startHdb hdb root (tmp </> "hdb.log")) stopHdb $ \p -> do
          connected <- connectClient (requestTraceFile req) (hdbPort p) 30 (hdbRunning p)
          case connected of
            Left problem -> failed req (EndFailed problem)
            Right client -> action req client `finally` closeClient client

runSession :: SnapshotRequest -> Client -> IO SnapshotResult
runSession req client = do
  configured <- setUp client req
  (statuses, stops, end) <- case configured of
    -- The program did not start, so there is nothing to disconnect from.
    -- Stopping hdb ends the session.
    Left end -> pure ([], [], end)
    Right (statuses, _) -> do
      (stops, end) <- collectStops client req
      -- After a timeout the program still runs, and hdb cannot answer a
      -- disconnect request then. So skip it: stopping hdb ends the session.
      case end of
        EndTimeout _ -> pure ()
        _ -> disconnect client
      pure (statuses, stops, end)
  output <- programOutput client
  end' <- withHdbOutput client end
  pure (SnapshotResult (requestProjectRoot req) statuses stops output end')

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
  | WaitFailed End

collectStops :: Client -> SnapshotRequest -> IO ([Stop], End)
collectStops client req = waitForStop client (requestStopTimeout req) >>= go []
  where
    go stops waited = case waited of
      Finished code -> pure (reverse stops, EndFinished code)
      WaitFailed end -> pure (reverse stops, end)
      Stopped body -> do
        stop <- inspectStop client req body
        let stops' = stop : stops
        if length stops' >= requestMaxStops req
          then pure (reverse stops', EndStopLimit)
          else case stoppedThreadId body of
            Nothing ->
              pure (reverse stops', EndFailed "hdb did not say which thread stopped, so mistnet cannot continue")
            Just thread -> resume client (requestStopTimeout req) ResumeContinue thread >>= go stops'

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
      timedOut Nothing = WaitFailed (EndTimeout seconds)
  loop Nothing

-- | Collect the exception, the stack, the local variables and the values of
-- the expressions. Lazy variables stay unevaluated: mistnet never expands
-- them, because an expansion that throws ends the hdb session (hdb issue
-- #405). Values come from @evaluate@ only.
inspectStop :: Client -> SnapshotRequest -> StoppedBody -> IO Stop
inspectStop client req body = do
  let thread = stoppedThreadId body
  exception <- case thread of
    Just t
      | stoppedReason body == "exception" ->
          Just <$> query client "exceptionInfo" (object ["threadId" .= t]) fromBody
    _ -> pure Nothing
  frames <- case thread of
    Just t -> stackOf client t
    Nothing -> pure (Left "hdb did not say which thread stopped")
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
