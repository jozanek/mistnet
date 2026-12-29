{-# LANGUAGE OverloadedStrings #-}

-- | Debug sessions with state: through the core ("Mistnet.Session"), and
-- through the MCP server. Every way to end a session must stop hdb.
module SessionTests (sessionTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (replicateM)
import Data.Aeson (Value, object, (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import FailureTests (sentDisconnect)
import McpTests (Server (..), callTool, handshake, send, toolCall)
import Mistnet.Render (renderSessionReply)
import Mistnet.Run.Types
import Mistnet.Session
import SignalTests (agentPid, childPids, descendants, stillRunning, stopAndCheck, waitFor, withAgent)
import System.Directory (makeAbsolute)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hClose)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Process (getProcessID)
import System.Posix.Signals (sigKILL, sigTERM, signalProcess)
import System.Process (readProcessWithExitCode, waitForProcess)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

sessionTests :: TestTree
sessionTests =
  testGroup
    "Sessions"
    [ goldenVsString "a session steps through the program" "test/integration/golden/session-steps.txt" $ do
        root <- makeAbsolute "test/integration/programs/steps"
        sessions <- newSessions 600
        let req =
              (defaultRequest root "app/Main.hs")
                { requestArgs = ["noloop"]
                , requestBreakpoints = [breakpointAt "app/Main.hs" 19]
                }
        calls <-
          sequence
            [ (,) "start, with a breakpoint at line 19" <$> startSession sessions req
            , (,) "step_in" <$> stepSession sessions ResumeStepIn
            , (,) "step_in" <$> stepSession sessions ResumeStepIn
            , (,) "evaluate x and show (x + 1)" <$> evaluateInSession sessions ["x", "show (x + 1)"]
            , (,) "next" <$> stepSession sessions ResumeNext
            , (,) "next" <$> stepSession sessions ResumeNext
            , (,) "breakpoints: line 12" <$> setSessionBreakpoints sessions [breakpointAt "app/Main.hs" 12] Nothing
            , (,) "continue" <$> stepSession sessions ResumeContinue
            , (,) "evaluate r" <$> evaluateInSession sessions ["r"]
            , (,) "continue" <$> stepSession sessions ResumeContinue
            , (,) "continue, after the end" <$> stepSession sessions ResumeContinue
            ]
            `finally` closeSessions sessions
        pure (transcript calls)
    , testCase "several breakpoints of one file, set at a stop, all stop the program" $ do
        root <- makeAbsolute "test/integration/programs/counter"
        sessions <- newSessions 600
        flip finally (closeSessions sessions) $ do
          started <-
            startSession sessions (defaultRequest root "app/Main.hs") {requestBreakpoints = [breakpointAt "app/Main.hs" 7]}
          assertStopped started
          let specs = [breakpointAt "app/Main.hs" 17, breakpointAt "app/Main.hs" 9]
          set <- setSessionBreakpoints sessions specs Nothing
          answerOf set
            @?= Just (BreakpointsSet [BreakpointStatus spec (Verified (Just (breakpointLine spec))) | spec <- specs])
          moves <- replicateM 4 (stepSession sessions ResumeContinue)
          [frameLine frame | Reply _ (Moved (OutcomeStop _ Stop {stopFrames = frame : _}) _ _) <- moves] @?= [17, 17, 17, 9]
    , testCase "while the program runs, evaluation and breakpoints wait for a stop" $
        withSystemTempDirectory "mistnet-test" $ \tmp -> do
          let trace = tmp </> "trace.jsonl"
          root <- makeAbsolute "test/integration/programs/idle"
          sessions <- newSessions 600
          flip finally (closeSessions sessions) $ do
            started <-
              startSession
                sessions
                (defaultRequest root "app/Main.hs") {requestStopTimeout = 3, requestTraceFile = Just trace}
            answerOf started @?= Just (Started [] (OutcomeRunning 3) [] "waiting\n")
            evaluated <- evaluateInSession sessions ["1 + 1"]
            answerOf evaluated @?= Just ProgramRuns
            set <- setSessionBreakpoints sessions [breakpointAt "app/Main.hs" 9] Nothing
            answerOf set @?= Just ProgramRuns
            stepped <- stepSession sessions ResumeContinue
            answerOf stepped @?= Just (Moved (OutcomeRunning 3) [] "")
            ended <- endSession sessions
            answerOf ended @?= Just (EndedOnRequest [] "")
            hdbs <- ownHdbs
            hdbs @?= []
            -- hdb does not answer disconnect while the program runs.
            sent <- sentDisconnect trace
            assertBool "mistnet sent disconnect while the program ran" (not sent)
            after <- stepSession sessions ResumeContinue
            after @?= NoSession ExitEnded
    , testCase "a program whose interpreter dies did not finish" $ do
        root <- makeAbsolute "test/integration/programs/idle"
        sessions <- newSessions 600
        flip finally (closeSessions sessions) $ do
          started <- startSession sessions (defaultRequest root "app/Main.hs") {requestStopTimeout = 3}
          answerOf started @?= Just (Started [] (OutcomeRunning 3) [] "waiting\n")
          -- The program runs in a child process of hdb. Without it, hdb ends
          -- the debug session.
          interpreters <- ownHdbs >>= fmap concat . mapM (childPids . read)
          assertBool "hdb has no child process" (not (null interpreters))
          mapM_ (signalProcess sigKILL) interpreters
          stepped <- stepSession sessions ResumeContinue
          case answerOf stepped of
            Just (Moved (OutcomeEnd (EndAborted message)) [] "") -> assertContains message "Aborted debugger thread:"
            other -> assertFailure ("expected that hdb ended the debug session, got " ++ show other)
          after <- stepSession sessions ResumeContinue
          after @?= NoSession ExitEnded
    , testCase "a session ends after the idle time, and hdb stops" $ do
        sessions <- newSessions 2
        started <- startCounter sessions
        assertStopped started
        waitFor "hdb to stop after the idle time" (null <$> ownHdbs)
        after <- stepSession sessions ResumeContinue
        after @?= NoSession (ExitIdle 2)
    , testCase "a new start ends the open session" $ do
        sessions <- newSessions 600
        flip finally (closeSessions sessions) $ do
          startCounter sessions >>= assertStopped
          startCounter sessions >>= assertStopped
          hdbs <- ownHdbs
          length hdbs @?= 1
        hdbs <- ownHdbs
        hdbs @?= []
    , testCase "a project that cabal cannot load ends the session at once" $
        withSystemTempDirectory "mistnet-test" $ \tmp -> do
          let trace = tmp </> "trace.jsonl"
          root <- makeAbsolute "test/integration/programs/nodep"
          sessions <- newSessions 600
          started <- startSession sessions (defaultRequest root "app/Main.hs") {requestTraceFile = Just trace}
          case started of
            Reply _ (Started [] (OutcomeEnd (EndLoadFailed _)) _ _) -> pure ()
            other -> assertFailure ("expected a failed load, got " ++ show other)
          after <- stepSession sessions ResumeContinue
          after @?= NoSession ExitEnded
          hdbs <- ownHdbs
          hdbs @?= []
          -- The program did not start, so there is nothing to disconnect from.
          sent <- sentDisconnect trace
          assertBool "mistnet sent disconnect after a failed load" (not sent)
    , testCase "a program that finishes before its first stop ends the session with disconnect" $
        withSystemTempDirectory "mistnet-test" $ \tmp -> do
          let trace = tmp </> "trace.jsonl"
          root <- makeAbsolute "test/integration/programs/counter"
          sessions <- newSessions 600
          started <- startSession sessions (defaultRequest root "app/Main.hs") {requestTraceFile = Just trace}
          case started of
            Reply _ (Started [] (OutcomeEnd EndFinished) _ _) -> pure ()
            other -> assertFailure ("expected the end of the program, got " ++ show other)
          -- The program finished, so hdb answers disconnect at once.
          sent <- sentDisconnect trace
          assertBool "mistnet sent no disconnect after the end of the program" sent
    , testCase "a session thread that fails says why" $
        withSystemTempDirectory "mistnet-test" $ \tmp -> do
          -- The file is not executable, so the start of hdb throws an
          -- exception in the session thread.
          let notHdb = tmp </> "hdb"
          writeFile notHdb ""
          root <- makeAbsolute "test/integration/programs/counter"
          sessions <- newSessions 600
          started <- startSession sessions (defaultRequest root "app/Main.hs") {requestHdb = Just notHdb}
          case started of
            Reply _ (StartFailed (ExitFailed problem)) | not (T.null problem) -> pure ()
            other -> assertFailure ("expected a failed session with its reason, got " ++ show other)
          after <- stepSession sessions ResumeContinue
          case after of
            NoSession (ExitFailed _) -> pure ()
            other -> assertFailure ("expected the failure of the last session, got " ++ show other)
    , testCase "a session through the MCP server, ended by session_end" $ do
        root <- makeAbsolute "test/integration/programs/counter"
        withAgent ["mcp"] $ \agent (input, output) -> do
          let server = Server input output
          handshake server
          started <- callTool server 2 "session_start" (counterArguments root)
          assertContains started "Stop 1: breakpoint"
          assertContains started "The session is open, and the program is stopped."
          stepped <- callTool server 3 "session_step" ["action" .= ("continue" :: Text)]
          assertContains stepped "Stop 2: breakpoint"
          assertContains stepped "New program output:\n  apple: 6\n"
          evaluated <- callTool server 4 "session_evaluate" ["expressions" .= ["itemPrice item" :: Text]]
          evaluated @?= "Expressions:\n  itemPrice item :: Int = 5\n"
          pid <- agentPid agent
          hdbs <- childPids pid
          assertBool "hdb does not run as a child of mistnet" (not (null hdbs))
          ended <- callTool server 5 "session_end" []
          assertContains ended "End: mistnet ended the session. The program did not finish."
          running <- stillRunning 50 hdbs
          running @?= []
          after <- callTool server 6 "session_step" ["action" .= ("next" :: Text)]
          after @?= "There is no open session. Start a session first.\n"
    , testCase "session_breakpoints keeps, removes and replaces expressions" $ do
        root <- makeAbsolute "test/integration/programs/counter"
        withAgent ["mcp"] $ \agent (input, output) -> do
          let server = Server input output
          handshake server
          started <-
            callTool
              server
              2
              "session_start"
              [ "project" .= root
              , "breakpoints" .= (["app/Main.hs:17"] :: [Text])
              , "expressions" .= (["itemName item", "doubled"] :: [Text])
              ]
          assertContains started "itemName item :: String = \"apple\""
          assertContains started "doubled :: Int = 6"
          -- Without expressions, the expressions from session_start stay.
          _ <- callTool server 3 "session_breakpoints" ["breakpoints" .= (["app/Main.hs:17"] :: [Text])]
          second <- callTool server 4 "session_step" ["action" .= ("continue" :: Text)]
          assertContains second "itemName item :: String = \"bread\""
          assertContains second "doubled :: Int = 10"
          -- An empty list removes the expressions for later stops.
          _ <-
            callTool
              server
              5
              "session_breakpoints"
              ["breakpoints" .= (["app/Main.hs:17"] :: [Text]), "expressions" .= ([] :: [Text])]
          third <- callTool server 6 "session_step" ["action" .= ("continue" :: Text)]
          assertContains third "Stop 3: breakpoint"
          assertBool (T.unpack third) (not ("Expressions:" `T.isInfixOf` third))
          -- New expressions replace the old ones at later stops.
          _ <-
            callTool
              server
              7
              "session_breakpoints"
              [ "breakpoints" .= (["app/Main.hs:9"] :: [Text])
              , "expressions" .= (["sum (map itemPrice items)"] :: [Text])
              ]
          fourth <- callTool server 8 "session_step" ["action" .= ("continue" :: Text)]
          assertContains fourth "Stop 4: breakpoint"
          assertContains fourth "sum (map itemPrice items) :: Int = 15"
          assertBool (T.unpack fourth) (not ("doubled" `T.isInfixOf` fourth))
          pid <- agentPid agent
          processes <- descendants pid
          finished <- callTool server 9 "session_step" ["action" .= ("continue" :: Text)]
          assertContains finished "End: the program finished."
          running <- stillRunning 50 processes
          running @?= []
    , testCase "a session with no verified breakpoint keeps the load until session_step starts the program" $ do
        root <- makeAbsolute "test/integration/programs/counter"
        withAgent ["mcp"] $ \agent (input, output) -> do
          let server = Server input output
          handshake server
          -- Line 13 is empty, so hdb verifies no breakpoint and mistnet does
          -- not start the program yet.
          started <-
            callTool
              server
              2
              "session_start"
              [ "project" .= root
              , "breakpoints" .= (["app/Main.hs:13"] :: [Text])
              , "expressions" .= (["itemName item"] :: [Text])
              ]
          started
            @?= "Breakpoints:\n  app/Main.hs:13  not verified: hdb cannot stop at this line\n\n\
                \hdb verified no breakpoint, so mistnet did not start the program.\
                \ The session is open.\
                \ Set breakpoints and step to start the program, or end the session.\n"
          evaluated <- callTool server 3 "session_evaluate" ["expressions" .= (["1 + 1"] :: [Text])]
          evaluated
            @?= "The program has not started, so there is no stop.\
                \ Set breakpoints and step to start the program, or end the session.\n"
          set <- callTool server 4 "session_breakpoints" ["breakpoints" .= (["app/Main.hs:17"] :: [Text])]
          set @?= "Breakpoints:\n  app/Main.hs:17  verified\n"
          firstStop <- callTool server 5 "session_step" ["action" .= ("continue" :: Text)]
          assertContains firstStop "Stop 1: breakpoint"
          assertContains firstStop "itemName item :: String = \"apple\""
          assertContains firstStop "New program output:\n  start\n"
          assertContains firstStop "Note: _ is a value that the program has not evaluated yet."
          pid <- agentPid agent
          processes <- descendants pid
          ended <- callTool server 6 "session_end" []
          ended @?= "End: mistnet ended the session. The program did not finish.\n"
          running <- stillRunning 50 processes
          running @?= []
    , testCase "the end of stdin ends the session and stops hdb" $ do
        root <- makeAbsolute "test/integration/programs/counter"
        withAgent ["mcp"] $ \agent (input, output) -> do
          let server = Server input output
          handshake server
          started <- callTool server 2 "session_start" (counterArguments root)
          assertContains started "Stop 1: breakpoint"
          pid <- agentPid agent
          processes <- descendants pid
          assertBool "hdb does not run as a child of mistnet" (not (null processes))
          hClose input
          code <- timeout 30000000 (waitForProcess agent)
          assertBool "mistnet did not exit after the end of stdin" (isJust code)
          running <- stillRunning 50 processes
          running @?= []
    , testCase "a cancelled session_start stops hdb" $ do
        root <- makeAbsolute "test/integration/programs/idle"
        withAgent ["mcp"] $ \agent (input, output) -> do
          let server = Server input output
          handshake server
          -- The idle program never stops, so the call waits for 120 s.
          send server (toolCall 2 "session_start" ["project" .= root, "timeout" .= (120 :: Int)])
          pid <- agentPid agent
          waitFor "hdb" (not . null <$> childPids pid)
          -- Give hdb the time to load the program and to start its interpreter.
          threadDelay 3000000
          processes <- descendants pid
          send server (cancelled 2)
          running <- stillRunning 50 processes
          running @?= []
          after <- callTool server 3 "session_step" ["action" .= ("continue" :: Text)]
          after @?= "There is no open session. Start a session first.\n"
    , testCase "after a cancelled session_step, the session still answers" $ do
        root <- makeAbsolute "test/integration/programs/idle"
        withAgent ["mcp"] $ \agent (input, output) -> do
          let server = Server input output
          handshake server
          started <- callTool server 2 "session_start" ["project" .= root, "timeout" .= (3 :: Int)]
          assertContains started "It still runs, and the session is open."
          send server (toolCall 3 "session_step" ["action" .= ("continue" :: Text)])
          send server (cancelled 3)
          pid <- agentPid agent
          processes <- descendants pid
          ended <- callTool server 4 "session_end" []
          assertContains ended "End: mistnet ended the session. The program did not finish."
          running <- stillRunning 50 processes
          running @?= []
    , testCase "SIGTERM with an open session stops hdb" $ do
        root <- makeAbsolute "test/integration/programs/counter"
        withAgent ["mcp"] $ \agent (input, output) -> do
          let server = Server input output
          handshake server
          started <- callTool server 2 "session_start" (counterArguments root)
          assertContains started "Stop 1: breakpoint"
          stopAndCheck agent sigTERM (ExitFailure 143)
    ]

startCounter :: Sessions -> IO Reply
startCounter sessions = do
  root <- makeAbsolute "test/integration/programs/counter"
  startSession sessions (defaultRequest root "app/Main.hs") {requestBreakpoints = [breakpointAt "app/Main.hs" 17]}

counterArguments :: FilePath -> [Pair]
counterArguments root = ["project" .= root, "breakpoints" .= ["app/Main.hs:17" :: Text]]

assertStopped :: Reply -> IO ()
assertStopped (Reply _ (Started _ (OutcomeStop 1 _) _ _)) = pure ()
assertStopped other = assertFailure ("expected the first stop, got " ++ show other)

answerOf :: Reply -> Maybe Answer
answerOf (Reply _ answer) = Just answer
answerOf (NoSession _) = Nothing

-- | The hdb processes that this test process started.
ownHdbs :: IO [String]
ownHdbs = do
  me <- getProcessID
  (_, out, _) <- readProcessWithExitCode "pgrep" ["-P", show me, "hdb"] ""
  pure (lines out)

-- | The notification that cancels a request.
cancelled :: Int -> Value
cancelled requestId =
  object
    [ "jsonrpc" .= ("2.0" :: Text)
    , "method" .= ("notifications/cancelled" :: Text)
    , "params" .= object ["requestId" .= requestId]
    ]

assertContains :: Text -> Text -> IO ()
assertContains text part = assertBool (T.unpack text) (part `T.isInfixOf` text)

-- | Each call, and the text of its answer.
transcript :: [(Text, Reply)] -> BL.ByteString
transcript calls =
  BL.fromStrict . TE.encodeUtf8 $
    T.concat [">> " <> name <> "\n" <> renderSessionReply reply <> "\n" | (name, reply) <- calls]
