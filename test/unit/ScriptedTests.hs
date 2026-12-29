{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The core against a scripted DAP peer ("ScriptedPeer"). These tests need
-- no hdb. They cover paths that real hdb does not take on request, and they
-- check which requests mistnet sends, for a snapshot and for a session.
--
-- Other test modules use the helpers to run scripts of their own.
module ScriptedTests
  ( scriptedTests

    -- * Helpers
  , Scripted (..)
  , runScripted
  , withProject
  , atFirstStop
  , disconnected
  , int
  ) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (finally)
import Data.Aeson (FromJSON, Key, Value (..), object, toJSON, withObject, (.:), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import MCP.Server (Content (..), ToolResult (..), anonymousContext)
import MCP.Server qualified as Mcp
import Mistnet.Mcp (mcpTools)
import Mistnet.Render (renderSessionReply, renderSnapshot)
import Mistnet.Run (evaluateInRun, finishRun, setRunBreakpoints, stepRun, withRun)
import Mistnet.Run.Types
import Mistnet.Session
import Mistnet.Snapshot
import ScriptedPeer
import System.Directory (canonicalizePath, createDirectoryIfMissing, createDirectoryLink)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

scriptedTests :: TestTree
scriptedTests =
  testGroup
    "Scripted peer"
    [ testCase "a run to a stop and to the end" $
        withProject $ \root -> do
          let spec = breakpointAt "app/Main.hs" 5
              script =
                startUp [on "setBreakpoints" [breakpointReply True]] [stopped]
                  ++ stopSteps root
                  ++ [ on
                         "continue"
                         (Respond Null : output "stdout" "done\n" : programReturns)
                     , disconnected
                     ]
          scripted <- runScripted root (\r -> r {requestBreakpoints = [spec]}) 5 script
          scriptedReport scripted @?= []
          let result = scriptedResult scripted
          resultBreakpoints result @?= [BreakpointStatus spec (Verified (Just 5))]
          resultStops result @?= [firstStop root]
          resultOutput result @?= "done\n"
          resultEnd result @?= RunEnded EndFinished
    , testCase "the peer reports a request that the script does not expect" $
        withProject $ \root -> do
          scripted <- runScripted root id 1 [on "initialize" [Respond (object [])]]
          scriptedReport scripted @?= ["got the request launch, expected no more requests"]
          resultEnd (scriptedResult scripted)
            @?= RunEnded (EndFailed (ClientFailure (Failed "launch" (Just "unexpected request"))))
    , testCase "the launch request has the real path of a project folder behind a symbolic link" $
        withProject $ \root -> do
          let link = takeDirectory root </> "link"
          createDirectoryLink root link
          scripted <- runScripted link id 1 (startUp [] programReturns ++ [disconnected])
          scriptedReport scripted @?= []
          resultProjectRoot (scriptedResult scripted) @?= root
          [(argument "projectRoot" arguments, argument "entryFile" arguments) | ("launch", arguments) <- scriptedRequests scripted]
            @?= [(Just root, Just (root </> "app" </> "Main.hs"))]
    , testCase "a terminated event while mistnet waits for a reply is a failed load, without disconnect" $
        withProject $ \root -> do
          let script =
                [ on "initialize" [Respond (object [])]
                , on "launch" [Respond Null, Emit "initialized" Null]
                , on
                    "setExceptionBreakpoints"
                    [output "console" "cannot load\n", Emit "terminated" Null]
                ]
          scripted <- runScripted root id 1 script
          scriptedReport scripted @?= []
          resultStops (scriptedResult scripted) @?= []
          resultEnd (scriptedResult scripted) @?= RunEnded (EndLoadFailed "cannot load\n")
    , testCase "a stopped event without a thread ID ends the run" $
        withProject $ \root -> do
          let script = startUp [] [Emit "stopped" (object ["reason" .= String "breakpoint"])] ++ [disconnected]
          scripted <- runScripted root id 1 script
          scriptedReport scripted @?= []
          resultStops (scriptedResult scripted) @?= []
          resultEnd (scriptedResult scripted) @?= RunEnded (EndFailed NoThread)
    , testCase "an exited event without a terminated event still ends the run" $
        withProject $ \root -> do
          let script = startUp [] [exited 0] ++ [disconnected]
          scripted <- runScripted root id 1 script
          scriptedReport scripted @?= []
          resultEnd (scriptedResult scripted) @?= RunEnded EndFinished
    , testGroup
        "the exited event says how the program ended"
        [ testCase name $
            withProject $ \root -> do
              let script = startUp [] (output "console" "the last message\n" : Emit "terminated" Null : codes) ++ [disconnected]
              scripted <- runScripted root id 1 script
              scriptedReport scripted @?= []
              resultEnd (scriptedResult scripted) @?= RunEnded end
        | (name, codes, end) <-
            [ ("main returned", [exited 0], EndFinished)
            , ("the program threw an exception", [exited 42], EndThrew)
            , ("hdb could not run the program", [exited 43], EndAborted "the last message\n")
            , ("no exited event: hdb ended the debug session", [], EndAborted "the last message\n")
            ]
        ]
    , testCase "hdb ends the debug session while the program goes on" $
        withProject $ \root -> do
          -- hdb answers continue at once. Then it sends a second reply to
          -- the same request, with the error.
          let script = atFirstStop root ++ [on "continue" (Respond Null : hdbAborts ++ [Refuse hdbCause]), disconnected]
          scripted <- runScripted root id 2 script
          scriptedReport scripted @?= []
          let result = scriptedResult scripted
          resultStops result @?= [firstStop root]
          resultOutput result @?= ""
          resultEnd result @?= RunEnded (EndAborted hdbCause)
    , testCase "hdb ends the debug session during a request at a stop, and also refuses the request" $
        withProject $ \root -> do
          let script = atFirstStop root ++ [on "evaluate" (hdbAborts ++ [Refuse hdbCause]), disconnected]
          scripted <- runScripted root (\r -> r {requestExpressions = ["x"]}) 2 script
          scriptedReport scripted @?= []
          let result = scriptedResult scripted
          -- The value is not the same in each run: mistnet sees the end of
          -- the session or the refused request first. The end is the same.
          map fst (concatMap stopValues (resultStops result)) @?= ["x"]
          resultEnd result @?= RunEnded (EndAborted hdbCause)
    , testCase "the program ends while mistnet looks at a stop" $
        withProject $ \root -> do
          let script = atFirstStop root ++ [on "evaluate" programReturns, disconnected]
          scripted <- runScripted root (\r -> r {requestExpressions = ["x"]}) 1 script
          scriptedReport scripted @?= []
          let result = scriptedResult scripted
          resultStops result @?= [(firstStop root) {stopValues = [("x", CouldNotEvaluate (ClientFailure Ended))]}]
          resultEnd result @?= RunEnded EndFinished
    , testCase "the connection closes during the load of the project" $
        withProject $ \root -> do
          let script = [on "initialize" [Respond (object [])], on "launch" [Hangup]]
          scripted <- runScripted root id 1 script
          scriptedReport scripted @?= []
          resultEnd (scriptedResult scripted) @?= RunEnded (EndFailed (ClientFailure (Closed ClosedByHdb)))
    , testCase "the connection closes during a request at a stop" $
        withProject $ \root -> do
          let script = startUp [] [stopped] ++ [on "stackTrace" [Hangup]]
          scripted <- runScripted root (\r -> r {requestExpressions = ["x"]}) 1 script
          scriptedReport scripted @?= []
          let result = scriptedResult scripted
          resultEnd result @?= RunEnded (EndFailed (ClientFailure (Closed ClosedByHdb)))
          case resultStops result of
            [stop] -> do
              stopProblems stop @?= [ClientFailure (Closed ClosedByHdb)]
              stopFrames stop @?= []
              stopLocals stop @?= []
              -- The peer closes the connection after it has read the request.
              -- mistnet waits for each reply, so no data is left unread, the
              -- close is a FIN and not a reset, and the reason is the same
              -- for the evaluation after it.
              stopValues stop @?= [("x", CouldNotEvaluate (ClientFailure (Closed ClosedByHdb)))]
            other -> assertFailure ("expected one stop, got " ++ show other)
    , testCase "the connection closes during an evaluation at the last stop" $
        withProject $ \root -> do
          let script = atFirstStop root ++ [on "evaluate" [Hangup]]
              closed = ClientFailure (Closed ClosedByHdb)
          scripted <- runScripted root (\r -> r {requestExpressions = ["x"]}) 1 script
          scriptedReport scripted @?= []
          let result = scriptedResult scripted
          resultStops result @?= [(firstStop root) {stopValues = [("x", CouldNotEvaluate closed)]}]
          resultEnd result @?= RunEnded (EndFailed closed)
    , testCase "the connection closes while the program goes on" $
        withProject $ \root -> do
          -- hdb replies to continue before it waits for the program. So an hdb
          -- that dies while the program runs closes the connection after the
          -- reply.
          let script = atFirstStop root ++ [on "continue" [Respond Null, Hangup]]
          scripted <- runScripted root id 2 script
          scriptedReport scripted @?= []
          let result = scriptedResult scripted
          resultStops result @?= [firstStop root]
          resultEnd result @?= RunEnded (EndFailed (ClientFailure (Closed ClosedByHdb)))
    , testCase "hdb verifies a breakpoint only for the path through the project folder" $
        withProject $ \root -> do
          let lib = takeDirectory root </> "lib" </> "Lib.hs"
              script =
                startUp [on "setBreakpoints" [breakpointReply False], on "setBreakpoints" [breakpointReply True]] programReturns
                  ++ [disconnected]
          scripted <- runScripted root (\r -> r {requestBreakpoints = [breakpointAt lib 5]}) 1 script
          scriptedReport scripted @?= []
          resultBreakpoints (scriptedResult scripted) @?= [BreakpointStatus (breakpointAt lib 5) (Verified (Just 5))]
          [argument "source" arguments >>= argument "path" | ("setBreakpoints", arguments) <- scriptedRequests scripted]
            @?= [Just lib, Just (root </> ".." </> "lib" </> "Lib.hs")]
    , testCase "breakpoints of one file, written in three ways, are set together" $
        withProject $ \root -> do
          let absolute = root </> "app" </> "Main.hs"
              specs = [breakpointAt "app/Main.hs" 7, breakpointAt absolute 17, breakpointAt "app/../app/Main.hs" 9]
              script =
                startUp (setting [[Just 7], [Just 17], [Just 9]]) programReturns
                  ++ [disconnected]
          scripted <- runScripted root (\r -> r {requestBreakpoints = specs}) 1 script
          scriptedReport scripted @?= []
          resultBreakpoints (scriptedResult scripted)
            @?= [ BreakpointStatus (breakpointAt "app/Main.hs" 7) (Verified (Just 7))
                , BreakpointStatus (breakpointAt absolute 17) (Verified (Just 17))
                , BreakpointStatus (breakpointAt "app/../app/Main.hs" 9) (Verified (Just 9))
                ]
          -- Each breakpoint alone, and then all of them, with one path.
          setRequests (scriptedRequests scripted)
            @?= [(Just absolute, lines') | lines' <- [[7], [17], [9], [7, 17, 9]]]
    , testCase "a breakpoint in a file outside the project folder that hdb never verifies gets a hint" $
        withProject $ \root -> do
          let lib = takeDirectory root </> "lib" </> "Lib.hs"
              -- mistnet keeps the first reply: the second one has a message.
              second = Respond (object ["breakpoints" .= [object ["verified" .= False, "message" .= String "other"]]])
              script =
                startUp [on "setBreakpoints" [breakpointReply False], on "setBreakpoints" [second]] programReturns
                  ++ [disconnected]
          scripted <- runScripted root (\r -> r {requestBreakpoints = [breakpointAt lib 5]}) 1 script
          scriptedReport scripted @?= []
          resultBreakpoints (scriptedResult scripted)
            @?= [BreakpointStatus (breakpointAt lib 5) (CannotStop (Just TryCabalProjectPath))]
    , testCase "no path of a file gets a hint when hdb verified a breakpoint of the file" $
        withProject $ \root -> do
          let lib = takeDirectory root </> "lib" </> "Lib.hs"
          answers <-
            answersOf root [(breakpointAt lib 4, [Just 4]), (breakpointAt "../lib/Lib.hs" 2, [Nothing])]
          answers @?= [Verified (Just 4), CannotStop Nothing]
    , testCase "an answer with a message from hdb, or without a reply, gets no hint" $
        withProject $ \root -> do
          let lib = takeDirectory root </> "lib" </> "Lib.hs"
              answerFor paths reply = do
                -- The same reply for each path of the file that mistnet tries.
                let script = startUp (replicate paths (on "setBreakpoints" [Respond reply])) programReturns ++ [disconnected]
                scripted <- runScripted root (\r -> r {requestBreakpoints = [breakpointAt lib 5]}) 1 script
                scriptedReport scripted @?= []
                pure (map statusAnswer (resultBreakpoints (scriptedResult scripted)))
          withMessage <- answerFor 2 (object ["breakpoints" .= [object ["verified" .= False, "message" .= String "no code"]]])
          withMessage @?= [NotVerified "no code"]
          -- No reply shows that hdb knows the file by the first path.
          withoutReply <- answerFor 1 (breakpointsReply [])
          withoutReply @?= [NoAnswer]
    , testCase "no reply for a breakpoint shows that hdb knows the file by this path" $
        withProject $ \root -> do
          let lib = takeDirectory root </> "lib" </> "Lib.hs"
              through = root </> ".." </> "lib" </> "Lib.hs"
              -- Line 6 has dead code and line 2 has no code. hdb does not know
              -- the first path, so it verifies nothing there. For the second
              -- path, it sends no reply for the dead code.
              specs = [breakpointAt lib 6, breakpointAt lib 2]
              script =
                startUp
                  [on "setBreakpoints" [Respond (breakpointsReply some)] | some <- [[Nothing], [Nothing], [], [Nothing]]]
                  programReturns
                  ++ [disconnected]
          scripted <- runScripted root (\r -> r {requestBreakpoints = specs}) 1 script
          scriptedReport scripted @?= []
          map statusAnswer (resultBreakpoints (scriptedResult scripted)) @?= [NoAnswer, CannotStop Nothing]
          -- mistnet sets no breakpoints together: hdb verified none.
          setRequests (scriptedRequests scripted) @?= [(Just lib, [6]), (Just lib, [2]), (Just through, [6]), (Just through, [2])]
    , testGroup
        "the paths of a breakpoint file, and its hint, when hdb verifies nothing"
        [ testCase name $
            withProject $ \root -> do
              let base = takeDirectory root
                  (file, paths, hint) = pathsAndHint base root
                  spec = breakpointAt file 5
                  script = startUp (replicate (length paths) (on "setBreakpoints" [breakpointReply False])) [Emit "terminated" Null] ++ [disconnected]
              createDirectoryLink (base </> "lib") (base </> "link")
              scripted <- runScripted root (\r -> r {requestBreakpoints = [spec]}) 1 script
              scriptedReport scripted @?= []
              setRequests (scriptedRequests scripted) @?= [(Just path, [5]) | path <- paths]
              resultBreakpoints (scriptedResult scripted) @?= [BreakpointStatus spec (CannotStop hint)]
        | (name, pathsAndHint) <- breakpointPathCases
        ]
    , testCase "the last breakpoint at a place replaces the earlier ones" $
        withProject $ \root -> do
          answers <-
            answersOf root [(inMain 12, [Just 12]), (inMain 13, [Just 12]), (inMain 20, [Just 20]), (inMain 14, [Just 12])]
          answers @?= [Replaced (inMain 14), Replaced (inMain 14), Verified (Just 20), Verified (Just 12)]
    , testCase "breakpoints of two files have no place in common" $
        withProject $ \root -> do
          let lib = takeDirectory root </> "lib" </> "Lib.hs"
              specs = [inMain 12, breakpointAt lib 12]
              reply = on "setBreakpoints" [Respond (breakpointsReply [Just 12])]
              script = startUp [reply, reply] programReturns ++ [disconnected]
          scripted <- runScripted root (\r -> r {requestBreakpoints = specs}) 1 script
          scriptedReport scripted @?= []
          map statusAnswer (resultBreakpoints (scriptedResult scripted)) @?= [Verified (Just 12), Verified (Just 12)]
    , testGroup
        "each breakpoint gets the answer from its own replies"
        [ testCase name $
            withProject $ \root -> do
              answers <- answersOf root [(spec, replies) | (spec, replies, _) <- breakpoints]
              answers @?= [answer | (_, _, answer) <- breakpoints]
        | (name, breakpoints) <-
            [
              ( "a line with three replies"
              ,
                [ (inMain 12, [Just 12, Just 12, Just 12], Verified (Just 12))
                , (inMain 5, [Just 5], Verified (Just 5))
                ]
              )
            ,
              ( "a line with dead code and a line without code"
              , [(inMain 11, [], NoAnswer), (inMain 40, [Nothing], CannotStop Nothing)]
              )
            ,
              ( "two lines with one start line, the first with dead code"
              , [(inMain 9, [], NoAnswer), (inMain 10, [Just 9], Verified (Just 9))]
              )
            ,
              ( "a skip together with a condition, and the same line without them"
              ,
                [ ((inMain 12) {breakpointSkip = Just 1, breakpointCondition = Just "x"}, [Nothing], SkipWithCondition)
                , (inMain 12, [Just 12], Verified (Just 12))
                ]
              )
            ]
        ]
    , testCase "a session removes the old breakpoints before it sets the new ones" $
        withProject $ \root -> do
          let main = root </> "app" </> "Main.hs"
              lib = takeDirectory root </> "lib" </> "Lib.hs"
              script =
                startUp [on "setBreakpoints" [breakpointReply True]] [stopped]
                  ++ stopSteps root
                  ++ [ on "setBreakpoints" [Respond (breakpointsReply [])]
                     , on "setBreakpoints" [Respond (breakpointsReply [Just 9])]
                     , disconnected
                     ]
          withPeer script $ \peer -> do
            sessions <- newSessionsWith (peerConnector peer) 600
            flip finally (closeSessions sessions) $ do
              started <- startSession sessions ((scriptedRequest root) {requestBreakpoints = [breakpointAt "app/Main.hs" 5]})
              started
                @?= Reply root (Started [BreakpointStatus (breakpointAt "app/Main.hs" 5) (Verified (Just 5))] (OutcomeStop 1 (firstStop root)) [] "")
              set <- setSessionBreakpoints sessions [breakpointAt lib 9] Nothing
              set @?= Reply root (BreakpointsSet [BreakpointStatus (breakpointAt lib 9) (Verified (Just 9))])
              _ <- endSession sessions
              pure ()
            peerReport peer >>= (@?= [])
            requests <- peerRequests peer
            -- The first request sets one breakpoint, the second removes it,
            -- and the third sets the new one in another file. In the same
            -- file, the new request alone would replace the old breakpoint.
            setRequests requests @?= [(Just main, [5]), (Just main, []), (Just lib, [9])]
    , testGroup
        "the expressions of a session after session_breakpoints"
        [ testCase name $
            withProject $ \root -> do
              let main = root </> "app" </> "Main.hs"
                  script =
                    startUp [on "setBreakpoints" [breakpointReply True]] [stopped]
                      ++ stopSteps root
                      ++ [evaluateReply "3"]
                      ++ [on "setBreakpoints" [Respond (breakpointsReply [])]]
                      ++ [on "setBreakpoints" [Respond (breakpointsReply [Just line])] | line <- newLines]
                      ++ [on "next" [Respond Null, stopped]]
                      ++ stopSteps root
                      ++ [evaluateReply value | (_, value) <- expected]
                      ++ [disconnected]
              withPeer script $ \peer -> do
                sessions <- newSessionsWith (peerConnector peer) 600
                let call = callMcpTool sessions
                flip finally (closeSessions sessions) $ do
                  started <-
                    call
                      "session_start"
                      [ ("project", toJSON root)
                      , ("breakpoints", toJSON ["app/Main.hs:5" :: Text])
                      , ("expressions", toJSON ["x" :: Text])
                      , ("timeout", toJSON (5 :: Int))
                      ]
                  started
                    @?= renderSessionReply
                      ( Reply
                          root
                          ( Started
                              [BreakpointStatus (inMain 5) (Verified (Just 5))]
                              (OutcomeStop 1 ((firstStop root) {stopValues = [("x", Typed "3" "Int")]}))
                              []
                              ""
                          )
                      )
                  set <- call "session_breakpoints" arguments
                  set
                    @?= renderSessionReply
                      (Reply root (BreakpointsSet [BreakpointStatus (inMain line) (Verified (Just line)) | line <- newLines]))
                  moved <- call "session_step" [("action", toJSON ("next" :: Text))]
                  moved
                    @?= renderSessionReply
                      ( Reply
                          root
                          ( Moved
                              (OutcomeStop 2 ((firstStop root) {stopValues = [(expr, Typed value "Int") | (expr, value) <- expected]}))
                              []
                              ""
                          )
                      )
                  _ <- call "session_end" []
                  pure ()
                peerReport peer >>= (@?= [])
                requests <- peerRequests peer
                setRequests requests @?= (Just main, [5]) : (Just main, []) : [(Just main, [line]) | line <- newLines]
                [argument "expression" arguments' | ("evaluate", arguments') <- requests]
                  @?= Just ("x" :: Text) : [Just expr | (expr, _) <- expected]
        | (name, arguments, newLines, expected) <-
            [
              ( "without expressions, the expressions from session_start stay"
              , [("breakpoints", toJSON ["app/Main.hs:9" :: Text])]
              , [9]
              , [("x", "4")]
              )
            ,
              ( "new expressions replace the old ones at later stops"
              , [("breakpoints", toJSON ["app/Main.hs:9" :: Text]), ("expressions", toJSON ["y" :: Text, "z"])]
              , [9]
              , [("y", "10"), ("z", "20")]
              )
            ,
              ( "an empty list removes the expressions for later stops"
              , [("breakpoints", toJSON ["app/Main.hs:9" :: Text]), ("expressions", toJSON ([] :: [Text]))]
              , [9]
              , []
              )
            ,
              ( "only expressions removes all breakpoints and replaces the expressions"
              , [("expressions", toJSON ["y" :: Text])]
              , []
              , [("y", "10")]
              )
            ]
        ]
    , testCase "hdb refuses a breakpoint request during the set-up" $
        withProject $ \root -> do
          end <- endOfSetUp root [Refuse "no"]
          end @?= RunEnded (EndFailed (ClientFailure (Failed "setBreakpoints" (Just "no"))))
    , testCase "a terminated event during a breakpoint request of the set-up is a failed load" $
        withProject $ \root -> do
          end <-
            endOfSetUp
              root
              [ Emit "output" (object ["category" .= String "console", "output" .= String "cannot load\n"])
              , Emit "terminated" Null
              ]
          end @?= RunEnded (EndLoadFailed "cannot load\n")
    , testCase "a reply to a breakpoint request that mistnet cannot read ends the set-up" $
        withProject $ \root ->
          endOfSetUp root [Respond (object [])] >>= \case
            RunEnded (EndFailed (UnreadableReply "setBreakpoints" _)) -> pure ()
            other -> assertFailure ("expected an unreadable reply, got " ++ show other)
    , testCase "hdb refuses a breakpoint request of a session" $
        withProject $ \root -> do
          let script = atFirstStop root ++ [on "setBreakpoints" [Refuse "no"], disconnected]
          withPeer script $ \peer -> do
            sessions <- newSessionsWith (peerConnector peer) 600
            flip finally (closeSessions sessions) $ do
              _ <- startSession sessions (scriptedRequest root)
              set <- setSessionBreakpoints sessions [inMain 5] Nothing
              set @?= Reply root (Moved (OutcomeEnd (EndFailed (ClientFailure (Failed "setBreakpoints" (Just "no"))))) [] "")
              after <- stepSession sessions ResumeContinue
              after @?= NoSession ExitEnded
            peerReport peer >>= (@?= [])
    , testCase "a session steps to the end of the program" $
        withProject $ \root -> do
          let script = atFirstStop root ++ [on "continue" (Respond Null : programReturns), disconnected]
          withPeer script $ \peer -> do
            sessions <- newSessionsWith (peerConnector peer) 600
            flip finally (closeSessions sessions) $ do
              started <- startSession sessions (scriptedRequest root)
              started @?= Reply root (Started [] (OutcomeStop 1 (firstStop root)) [] "")
              moved <- stepSession sessions ResumeContinue
              moved @?= Reply root (Moved (OutcomeEnd EndFinished) [] "")
              after <- stepSession sessions ResumeContinue
              after @?= NoSession ExitEnded
            peerReport peer >>= (@?= [])
    , testGroup "hdb goes away at a stop" (concatMap goneAtStop [lostConnection, endedDebugSession])
    , testCase "while the program runs, a session sends no request that needs a stop, and no disconnect" $
        withProject $ \root -> do
          -- No stop and no end: after the reply to configurationDone, the peer is silent.
          withPeer (startUp [] []) $ \peer -> do
            sessions <- newSessionsWith (peerConnector peer) 600
            flip finally (closeSessions sessions) $ do
              started <- startSession sessions ((scriptedRequest root) {requestStopTimeout = 1})
              started @?= Reply root (Started [] (OutcomeRunning 1) [] "")
              evaluated <- evaluateInSession sessions ["1 + 1"]
              evaluated @?= Reply root ProgramRuns
              set <- setSessionBreakpoints sessions [breakpointAt "app/Main.hs" 5] (Just ["y"])
              set @?= Reply root ProgramRuns
              ended <- endSession sessions
              ended @?= Reply root (EndedOnRequest [] "")
            peerReport peer >>= (@?= [])
    , testCase "a snapshot shows each distinct error of a breakpoint condition once" $
        withProject $ \root -> do
          let scopeErr = ["<interactive>:1:1: error: Variable not in scope: nope\n"]
              typeErr =
                [ "<interactive>:1:12: error: [GHC-83865]\n"
                , "    * Expected: Bool\n"
                , "        Actual: Int\n"
                ]
              thrownErr ghci =
                [ "bad\n"
                , "\n"
                , "HasCallStack backtrace:\n"
                , "  error, called at <interactive>:1:2 in interactive:Ghci" <> ghci <> "\n"
                , "\n"
                ]
              events =
                conditionFailed scopeErr
                  ++ conditionFailed scopeErr
                  ++ conditionFailed typeErr
                  ++ conditionFailed (thrownErr "4")
                  ++ conditionFailed typeErr
                  ++ conditionFailed (thrownErr "5")
                  ++ [output "stdout" "done\n"]
                  ++ programReturns
              spec = (inMain 5) {breakpointCondition = Just "nope"}
              script = startUp [on "setBreakpoints" [breakpointReply True]] events ++ [disconnected]
          scripted <- runScripted root (\r -> r {requestBreakpoints = [spec]}) 1 script
          scriptedReport scripted @?= []
          renderSnapshot (scriptedResult scripted)
            @?= "Breakpoints:\n  app/Main.hs:5 if nope  verified\n\n\
                \Breakpoint condition errors:\n\
                \  <interactive>:1:1: error: Variable not in scope: nope\n\
                \  <interactive>:1:12: error: [GHC-83865]\n\
                \        * Expected: Bool\n\
                \            Actual: Int\n\
                \  bad\n\n\
                \    HasCallStack backtrace:\n\
                \      error, called at <interactive>:1:2 in interactive:Ghci4\n\n\
                \Program output:\n  done\n\n\
                \End: the program finished.\n"
    , testCase "a console message between lines of a condition error does not cut the error" $
        withProject $ \root -> do
          let typeErr =
                [ "<interactive>:1:12: error: [GHC-83865]\n"
                , "    * Expected: Bool\n"
                , "        Actual: Int\n"
                ]
              events =
                take 1 (conditionFailed typeErr)
                  ++ [output "console" "Evaluation returned: ()\n"]
                  ++ drop 1 (conditionFailed typeErr)
                  ++ programReturns
              spec = (inMain 5) {breakpointCondition = Just "doubled && True"}
              script = startUp [on "setBreakpoints" [breakpointReply True]] events ++ [disconnected]
          scripted <- runScripted root (\r -> r {requestBreakpoints = [spec]}) 1 script
          scriptedReport scripted @?= []
          resultConditionErrors (scriptedResult scripted)
            @?= ["<interactive>:1:12: error: [GHC-83865]\n    * Expected: Bool\n        Actual: Int"]
    , testCase "a session shows new condition errors at a stop, after a timeout, and at the end" $
        withProject $ \root -> do
          let script =
                startUp [on "setBreakpoints" [breakpointReply True]] (conditionFailed ["nope\n"] ++ [stopped])
                  ++ stopSteps root
                  ++ [ on
                         "next"
                         ( Respond Null
                             : conditionFailed ["\"expression resultType is != Bool\"\n"]
                             ++ conditionFailed ["\"expression resultType is != Bool\"\n"]
                         )
                     ]
          withPeer script $ \peer -> do
            sessions <- newSessionsWith (peerConnector peer) 600
            let call name' arguments' =
                  snd (mcpTools sessions) anonymousContext name' (Map.fromList arguments') >>= \case
                    Right (Mcp.Complete ToolResult {toolResultIsError = False, toolResultContent = [ContentText text]}) ->
                      pure text
                    other -> assertFailure ("expected tool text, got " ++ show other)
            flip finally (closeSessions sessions) $ do
              started <-
                call
                  "session_start"
                  [ ("project", toJSON root)
                  , ("breakpoints", toJSON ["app/Main.hs:5 if nope" :: Text])
                  , ("timeout", toJSON (1 :: Int))
                  ]
              started
                @?= "Breakpoints:\n  app/Main.hs:5 if nope  verified\n\n\
                    \Stop 1: breakpoint\n  Stack:\n    Main.main  app/Main.hs:5:3\n  Locals:\n    x :: Int = 3\n\n\
                    \Breakpoint condition errors:\n  nope\n\n\
                    \Program output: none\n\n\
                    \The session is open, and the program is stopped.\n"
              timedOut <- call "session_step" [("action", toJSON ("next" :: Text))]
              timedOut
                @?= "Breakpoint condition errors:\n  \"expression resultType is != Bool\"\n\n\
                    \The program did not stop or finish within 1 s. It still runs, and the session is open.\
                    \ Step to wait for a stop, or end the session.\n"
              -- Neither old error comes again when the session ends with no new condition error.
              ended <- call "session_end" []
              ended @?= "End: mistnet ended the session. The program did not finish.\n"
            peerReport peer >>= (@?= [])
    , testCase "a half-received condition error at a timeout waits for the rest and shows in full later" $
        withProject $ \root -> do
          release <- newEmptyMVar
          let typeErr =
                [ "<interactive>:1:12: error: [GHC-83865]\n"
                , "    * Expected: Bool\n"
                , "        Actual: Int\n"
                ]
              events =
                take 1 (conditionFailed typeErr)
                  ++ [Pause (takeMVar release)]
                  ++ drop 1 (conditionFailed typeErr)
                  ++ programReturns
              script = startUp [on "setBreakpoints" [breakpointReply True]] events ++ [disconnected]
          withPeer script $ \peer -> do
            sessions <- newSessionsWith (peerConnector peer) 600
            flip finally (closeSessions sessions) $ do
              started <-
                startSession
                  sessions
                  (scriptedRequest root)
                    { requestBreakpoints = [(inMain 5) {breakpointCondition = Just "doubled && True"}]
                    , requestStopTimeout = 1
                    }
              started
                @?= Reply
                  root
                  ( Started
                      [BreakpointStatus ((inMain 5) {breakpointCondition = Just "doubled && True"}) (Verified (Just 5))]
                      (OutcomeRunning 1)
                      []
                      ""
                  )
              putMVar release ()
              moved <- stepSession sessions ResumeContinue
              moved
                @?= Reply
                  root
                  ( Moved
                      (OutcomeEnd EndFinished)
                      ["<interactive>:1:12: error: [GHC-83865]\n    * Expected: Bool\n        Actual: Int"]
                      ""
                  )
            peerReport peer >>= (@?= [])
    , testCase "a session shows condition errors when a step runs to the end of the program" $
        withProject $ \root -> do
          let failed = conditionFailed ["<interactive>:1:1: error: Variable not in scope: nope\n"]
              script =
                atFirstStop root
                  ++ [ on "setBreakpoints" [breakpointReply True]
                     , on "continue" (Respond Null : failed ++ output "stdout" "done\n" : programReturns)
                     , disconnected
                     ]
          withPeer script $ \peer -> do
            sessions <- newSessionsWith (peerConnector peer) 600
            let call name' arguments' =
                  snd (mcpTools sessions) anonymousContext name' (Map.fromList arguments') >>= \case
                    Right (Mcp.Complete ToolResult {toolResultIsError = False, toolResultContent = [ContentText text]}) ->
                      pure text
                    other -> assertFailure ("expected tool text, got " ++ show other)
            flip finally (closeSessions sessions) $ do
              _ <- call "session_start" [("project", toJSON root)]
              _ <- call "session_breakpoints" [("breakpoints", toJSON ["app/Main.hs:9 if nope == 1" :: Text])]
              moved <- call "session_step" [("action", toJSON ("continue" :: Text))]
              moved
                @?= "Breakpoint condition errors:\n\
                    \  <interactive>:1:1: error: Variable not in scope: nope\n\n\
                    \New program output:\n  done\n\n\
                    \End: the program finished.\n\
                    \The session is over.\n"
            peerReport peer >>= (@?= [])
    , testCase "a session with no verified breakpoint waits before starting the program"
        $ withSessionPeer
          ( \root ->
              beforeBreakpoints
                ++ [ on "setBreakpoints" [breakpointReply False]
                   , on "setBreakpoints" [Respond (breakpointsReply [Just 17])]
                   , on "configurationDone" [Respond Null, output "stdout" "start\n", stopped]
                   ]
                ++ stopSteps root
                ++ [evaluateReply "6", disconnected]
          )
        $ \root peer sessions -> do
          let main = root </> "app" </> "Main.hs"
              call = callMcpTool sessions
          started <-
            call
              "session_start"
              [ ("project", toJSON root)
              , ("breakpoints", toJSON ["app/Main.hs:13" :: Text])
              , ("expressions", toJSON ["x" :: Text])
              ]
          started
            @?= "Breakpoints:\n  app/Main.hs:13  not verified: hdb cannot stop at this line\n\n\
                \hdb verified no breakpoint, so mistnet did not start the program.\
                \ The session is open.\
                \ Set breakpoints and step to start the program, or end the session.\n"
          evaluated <- call "session_evaluate" [("expressions", toJSON ["1 + 1" :: Text])]
          evaluated
            @?= "The program has not started, so there is no stop.\
                \ Set breakpoints and step to start the program, or end the session.\n"
          set <-
            call
              "session_breakpoints"
              [ ("breakpoints", toJSON ["app/Main.hs:17" :: Text])
              , ("expressions", toJSON ["doubled" :: Text])
              ]
          set @?= "Breakpoints:\n  app/Main.hs:17  verified\n"
          moved <- call "session_step" [("action", toJSON ("continue" :: Text))]
          moved
            @?= renderSessionReply
              ( Reply
                  root
                  ( Moved
                      (OutcomeStop 1 ((firstStop root) {stopValues = [("doubled", Typed "6" "Int")]}))
                      []
                      "start\n"
                  )
              )
          ended <- call "session_end" []
          ended @?= "End: mistnet ended the session. The program did not finish.\n"
          requests <- peerRequests peer
          map fst requests
            @?= [ "initialize"
                , "launch"
                , "setExceptionBreakpoints"
                , "setBreakpoints"
                , "setBreakpoints"
                , "configurationDone"
                , "stackTrace"
                , "scopes"
                , "variables"
                , "evaluate"
                , "disconnect"
                ]
          setRequests requests @?= [(Just main, [13]), (Just main, [17])]
    , testCase "a second unverified breakpoint before the start warns and keeps waiting for session_step"
        $ withSessionPeer
          ( const
              ( beforeBreakpoints
                  ++ [ on "setBreakpoints" [breakpointReply False]
                     , on "setBreakpoints" [breakpointReply False]
                     , on "configurationDone" (Respond Null : programReturns)
                     , disconnected
                     ]
              )
          )
        $ \root peer sessions -> do
          let call = callMcpTool sessions
          _ <- call "session_start" [("project", toJSON root), ("breakpoints", toJSON ["app/Main.hs:13" :: Text])]
          set <- call "session_breakpoints" [("breakpoints", toJSON ["app/Main.hs:14" :: Text])]
          set
            @?= "Breakpoints:\n  app/Main.hs:14  not verified: hdb cannot stop at this line\n\n\
                \The program has not started. Without a verified breakpoint, a step can run it to the end.\n"
          requests <- peerRequests peer
          map fst requests
            @?= ["initialize", "launch", "setExceptionBreakpoints", "setBreakpoints", "setBreakpoints"]
          moved <- call "session_step" [("action", toJSON ("continue" :: Text))]
          moved @?= "End: the program finished.\nThe session is over.\n"
    , testCase "ending a session before the program starts sends no configurationDone and no disconnect" $
        withSessionPeer (const (beforeBreakpoints ++ [on "setBreakpoints" [breakpointReply False]])) $
          \root _ sessions -> do
            let call = callMcpTool sessions
            _ <- call "session_start" [("project", toJSON root), ("breakpoints", toJSON ["app/Main.hs:13" :: Text])]
            ended <- call "session_end" []
            ended @?= "End: mistnet ended the session. The program did not finish.\n"
    , testCase "session_step starts the program even when no breakpoint is verified"
        $ withSessionPeer
          ( const
              ( beforeBreakpoints
                  ++ [ on "setBreakpoints" [breakpointReply False]
                     , on "configurationDone" (Respond Null : programReturns)
                     , disconnected
                     ]
              )
          )
        $ \root _ sessions -> do
          let call = callMcpTool sessions
          _ <- call "session_start" [("project", toJSON root), ("breakpoints", toJSON ["app/Main.hs:13" :: Text])]
          moved <- call "session_step" [("action", toJSON ("next" :: Text))]
          moved @?= "End: the program finished.\nThe session is over.\n"
    , testCase "a session with an unverified breakpoint still starts when exception stops are set" $
        withSessionPeer (const (startUp [on "setBreakpoints" [breakpointReply False]] programReturns ++ [disconnected])) $
          \root _ sessions -> do
            let call = callMcpTool sessions
            started <-
              call
                "session_start"
                [ ("project", toJSON root)
                , ("breakpoints", toJSON ["app/Main.hs:13" :: Text])
                , ("exceptions", toJSON ("uncaught" :: Text))
                ]
            started
              @?= "Breakpoints:\n  app/Main.hs:13  not verified: hdb cannot stop at this line\n\n\
                  \Program output: none\n\nEnd: the program finished.\nThe session is over.\n"
    , testGroup
        "hdb goes away before the program starts in a session"
        [ testCase "the connection closes before session_evaluate, without disconnect" $
            withSessionPeer (const (beforeBreakpoints ++ [on "setBreakpoints" [breakpointReply False, Hangup]])) $
              \root _ sessions -> do
                let call = callMcpTool sessions
                _ <- call "session_start" [("project", toJSON root), ("breakpoints", toJSON ["app/Main.hs:13" :: Text])]
                evaluated <- call "session_evaluate" [("expressions", toJSON ["1 + 1" :: Text])]
                evaluated @?= "End: mistnet failed: hdb closed the connection\nThe session is over.\n"
                after <- call "session_step" [("action", toJSON ("continue" :: Text))]
                after @?= "There is no open session. Start a session first.\n"
        , testCase "hdb refuses session_breakpoints before the program starts, without disconnect"
            $ withSessionPeer
              ( const
                  ( beforeBreakpoints
                      ++ [ on "setBreakpoints" [breakpointReply False]
                         , on "setBreakpoints" [Refuse "no"]
                         ]
                  )
              )
            $ \root _ sessions -> do
              let call = callMcpTool sessions
              _ <- call "session_start" [("project", toJSON root), ("breakpoints", toJSON ["app/Main.hs:13" :: Text])]
              set <- call "session_breakpoints" [("breakpoints", toJSON ["app/Main.hs:17" :: Text])]
              set @?= "End: mistnet failed: hdb could not do setBreakpoints: no\nThe session is over.\n"
        , testCase "hdb aborts during configurationDone on session_step, without disconnect"
            $ withSessionPeer
              ( const
                  ( beforeBreakpoints
                      ++ [ on "setBreakpoints" [breakpointReply False]
                         , on "configurationDone" (hdbAborts ++ [Refuse hdbCause])
                         ]
                  )
              )
            $ \root _ sessions -> do
              let call = callMcpTool sessions
              _ <- call "session_start" [("project", toJSON root), ("breakpoints", toJSON ["app/Main.hs:13" :: Text])]
              moved <- call "session_step" [("action", toJSON ("continue" :: Text))]
              moved
                @?= "End: hdb ended the debug session before the program finished. Its last message:\n\
                    \  Aborted debugger thread: boom\nThe session is over.\n"
        ]
    ]

-- | Run a session test against a scripted peer, close the sessions, and check
-- that the peer saw no unexpected request.
withSessionPeer :: (FilePath -> Script) -> (FilePath -> Peer -> Sessions -> IO ()) -> IO ()
withSessionPeer script check =
  withProject $ \root ->
    withPeer (script root) $ \peer -> do
      sessions <- newSessionsWith (peerConnector peer) 600
      finally (check root peer sessions) (closeSessions sessions)
      peerReport peer >>= (@?= [])

-- | Call an MCP tool of the server, and return its text.
callMcpTool :: Sessions -> Text -> [(Text, Value)] -> IO Text
callMcpTool sessions name arguments =
  snd (mcpTools sessions) anonymousContext name (Map.fromList arguments) >>= \case
    Right (Mcp.Complete ToolResult {toolResultIsError = False, toolResultContent = [ContentText text]}) ->
      pure text
    other -> assertFailure ("expected tool text, got " ++ show other)

-- | The @output@ events that hdb sends when a breakpoint condition fails: one
-- event without a category for each line, and @Ignoring...\n@ at the end.
conditionFailed :: [Text] -> [Action]
conditionFailed [] = []
conditionFailed (first : rest) =
  outputLine ("Evaluation of conditional breakpoint expression failed with " <> first)
    : map outputLine rest
    ++ [outputLine "Ignoring...\n"]
  where
    outputLine line = Emit "output" (object ["output" .= String line])

-- | A way in which hdb goes away while mistnet waits for a reply.
data Gone = Gone
  { goneName :: String
  , goneActions :: [Action]
  , goneError :: ClientError
  -- ^ What the request at the stop gives.
  , goneEnd :: End
  , goneAfter :: [Step]
  -- ^ The requests that the peer still gets.
  }

lostConnection :: Gone
lostConnection =
  Gone "the connection closes" [Hangup] (Closed ClosedByHdb) (EndFailed (ClientFailure (Closed ClosedByHdb))) []

-- | The connection stays open, so the peer would report a @continue@ here.
endedDebugSession :: Gone
endedDebugSession = Gone "hdb ends the debug session" hdbAborts Ended (EndAborted hdbCause) [disconnected]

-- | The run ends as failed, and the snapshot and the session say the same.
goneAtStop :: Gone -> [TestTree]
goneAtStop gone =
  [ testCase (goneName gone <> ": a snapshot ends at stop limit " <> show limit) $
      withProject $ \root -> do
        scripted <-
          runScripted root (\r -> r {requestExpressions = ["x", "y"]}) limit $
            atFirstStop root ++ [evaluateReply "3", on "evaluate" (goneActions gone)] ++ goneAfter gone
        scriptedReport scripted @?= []
        resultStops (scriptedResult scripted) @?= [(firstStop root) {stopValues = values}]
        resultEnd (scriptedResult scripted) @?= RunEnded end
  | limit <- [1, 2]
  ]
    ++ [ testCase (goneName gone <> ": the start of a session") $
           inSession (const (startUp [] [stopped] ++ lost)) $ \root sessions started -> do
             started @?= Reply root (Started [] (OutcomeLastStop 1 (emptyStop root) end) [] "")
             isOver sessions
       , testCase (goneName gone <> ": a step of a session") $
           inSession (\root -> atFirstStop root ++ [on "next" [Respond Null, stopped]] ++ lost) $ \root sessions _ -> do
             moved <- stepSession sessions ResumeNext
             moved @?= Reply root (Moved (OutcomeLastStop 2 (emptyStop root) end) [] "")
             isOver sessions
       , testCase (goneName gone <> ": an evaluation in a session keeps the values before it")
           $ inSession
             (\root -> atFirstStop root ++ take 1 (stopSteps root) ++ [evaluateReply "3", on "evaluate" (goneActions gone)] ++ goneAfter gone)
           $ \root sessions _ -> do
             answer <- evaluateInSession sessions ["x", "y"]
             answer @?= Reply root (EvaluatedLast values end "")
             isOver sessions
       , testCase (goneName gone <> ": an evaluation without expressions") $
           inSession (\root -> atFirstStop root ++ lost) $ \root sessions _ -> do
             answer <- evaluateInSession sessions []
             answer @?= Reply root (EvaluatedLast [] end "")
             isOver sessions
       , testCase (goneName gone <> ": a change of the breakpoints in a session") $
           inSession (\root -> atFirstStop root ++ [on "setBreakpoints" (goneActions gone)] ++ goneAfter gone) $ \root sessions _ -> do
             answer <- setSessionBreakpoints sessions [inMain 5] (Just ["y"])
             answer @?= Reply root (Moved (OutcomeEnd end) [] "")
             isOver sessions
       , testCase (goneName gone <> ": a run that is over keeps its end") $
           withProject $ \root ->
             withPeer (atFirstStop root ++ lost) $ \peer -> do
               withRun (peerConnector peer) (scriptedRequest root) $ \run _ _ -> do
                 evaluateInRun run [] >>= (@?= EvaluatedAtStop [] (Just end))
                 setRunBreakpoints run [inMain 5] Nothing >>= (@?= Just (Left end))
                 stepRun run ResumeContinue >>= (@?= OutcomeEnd end)
                 finishRun run >>= (@?= "")
               peerReport peer >>= (@?= [])
       ]
  where
    failure = ClientFailure (goneError gone)
    end = goneEnd gone
    values = [("x", Typed "3" "Int"), ("y", CouldNotEvaluate failure)]
    lost = on "stackTrace" (goneActions gone) : goneAfter gone
    emptyStop root = (firstStop root) {stopFrames = [], stopLocals = [], stopProblems = [failure]}
    isOver sessions = stepSession sessions ResumeContinue >>= (@?= NoSession ExitEnded)
    inSession :: (FilePath -> Script) -> (FilePath -> Sessions -> Reply -> IO ()) -> IO ()
    inSession script check =
      withSessionPeer script $ \root _ sessions ->
        startSession sessions (scriptedRequest root) >>= check root sessions

-- | The requests of a run before the program starts, in the order of
-- mistnet: the breakpoint steps come between the exception breakpoints and
-- @configurationDone@. The actions go after the reply to @configurationDone@.
startUp :: [Step] -> [Action] -> [Step]
startUp breakpointSteps afterStart =
  beforeBreakpoints ++ breakpointSteps ++ [on "configurationDone" (Respond Null : afterStart)]

-- | The requests of a run before its first @setBreakpoints@ request.
beforeBreakpoints :: [Step]
beforeBreakpoints =
  [ on "initialize" [Respond (object [])]
  , on "launch" [Respond Null, Emit "initialized" Null]
  , on "setExceptionBreakpoints" [Respond (object [])]
  ]

-- | A run without breakpoints, up to the first stop, and the requests that
-- mistnet sends at it.
atFirstStop :: FilePath -> [Step]
atFirstStop root = startUp [] [stopped] ++ stopSteps root

-- | The end of a run that sends @disconnect@.
disconnected :: Step
disconnected = on "disconnect" [Respond Null]

-- | hdb's events when @main@ returned.
programReturns :: [Action]
programReturns = [Emit "terminated" Null, exited 0]

exited :: Int -> Action
exited code = Emit "exited" (object ["exitCode" .= int code])

-- | hdb's events when its own debugger thread died: the cause, and then the
-- end of the debug session, without an @exited@ event. Real hdb also refuses
-- the request that it worked on.
hdbAborts :: [Action]
hdbAborts = [output "console" hdbCause, Emit "terminated" Null]

hdbCause :: Text
hdbCause = "Aborted debugger thread: boom\n"

-- | An @output@ event with this category and text.
output :: Text -> Text -> Action
output category text = Emit "output" (object ["category" .= category, "output" .= text])

-- | The reply to a @setBreakpoints@ request with one breakpoint. A breakpoint
-- that is verified is at line 5.
breakpointReply :: Bool -> Action
breakpointReply verified = Respond (breakpointsReply [if verified then Just 5 else Nothing])

-- | The body of the reply to a @setBreakpoints@ request, with one reply for
-- each element: a verified breakpoint at the line, or, for 'Nothing', a
-- breakpoint that is not verified. One line has one place.
breakpointsReply :: [Maybe Int] -> Value
breakpointsReply replies = object ["breakpoints" .= map (maybe notVerified verifiedAt) replies]
  where
    notVerified = object ["verified" .= False]
    verifiedAt line =
      object ["verified" .= True, "line" .= int line, "column" .= int 3, "endLine" .= int line, "endColumn" .= int 9]

-- | The requests that set the breakpoints of one file, when hdb knows its
-- first path or verifies none. Each element has the replies for one
-- breakpoint. The requests are: each breakpoint alone, and then all of them,
-- when there are several and hdb verified one.
setting :: [[Maybe Int]] -> [Step]
setting replies = [on "setBreakpoints" [Respond (breakpointsReply some)] | some <- replies ++ together]
  where
    together = [concat replies | length replies > 1, any (any isJust) replies]

-- | The files of breakpoints, each with its name in the tests. The function
-- takes the folder that holds the project folder, and the project folder. It
-- gives the file as the user writes it, the paths that mistnet tries in this
-- order, and the hint. @link@ is a symbolic link to @lib@. mistnet tries
-- paths of files that do not exist too.
breakpointPathCases :: [(String, FilePath -> FilePath -> (FilePath, [FilePath], Maybe PathHint))]
breakpointPathCases =
  [ ("a relative path", \_ root -> ("src/A.hs", [root </> "src/A.hs"], Nothing))
  , ("a relative path with ..", \_ root -> ("../lib/Lib.hs", [root </> "../lib/Lib.hs"], Just TryAbsolutePath))
  , ("an absolute path inside the project folder", \_ root -> (root </> "src/A.hs", [root </> "src/A.hs"], Nothing))
  ,
    ( "an absolute path next to the project folder"
    , \base root -> (base </> "lib/Lib.hs", [base </> "lib/Lib.hs", root </> "../lib/Lib.hs"], Just TryCabalProjectPath)
    )
  ,
    ( "an absolute path further away"
    , \base root ->
        let other = takeDirectory base </> "mistnet-other/lib/Lib.hs"
         in (other, [other, root </> "../../mistnet-other/lib/Lib.hs"], Just TryCabalProjectPath)
    )
  ,
    ( "a folder with the same start as the project folder"
    , \_ root -> (root ++ "2/A.hs", [root ++ "2/A.hs", root </> "../proj2/A.hs"], Just TryCabalProjectPath)
    )
  ,
    ( "an absolute path behind a symbolic link"
    , \base root ->
        ( base </> "link/Lib.hs"
        , [base </> "link/Lib.hs", base </> "lib/Lib.hs", root </> "../lib/Lib.hs"]
        , Just TryCabalProjectPath
        )
    )
  ]

-- | The end of a run with one breakpoint, when hdb does these actions for
-- its request. The program does not start, so mistnet sends no request after
-- it.
endOfSetUp :: FilePath -> [Action] -> IO SnapshotEnd
endOfSetUp root actions = do
  let script = beforeBreakpoints ++ [on "setBreakpoints" actions]
  scripted <- runScripted root (\r -> r {requestBreakpoints = [inMain 5]}) 1 script
  scriptedReport scripted @?= []
  pure (resultEnd (scriptedResult scripted))

-- | A breakpoint in @app/Main.hs@.
inMain :: Int -> BreakpointSpec
inMain = breakpointAt "app/Main.hs"

-- | An @evaluate@ step that returns this @Int@ value.
evaluateReply :: Text -> Step
evaluateReply value =
  on "evaluate" [Respond (object ["result" .= String value, "type" .= String "Int", "variablesReference" .= int 0])]

-- | A @stopped@ event of thread 1.
stopped :: Action
stopped = Emit "stopped" (object ["reason" .= String "breakpoint", "threadId" .= int 1])

-- | The requests at a stop without expressions, and their replies.
stopSteps :: FilePath -> [Step]
stopSteps root =
  [ on "stackTrace" [Respond (object ["stackFrames" .= [frame]])]
  , on "scopes" [Respond (object ["scopes" .= [scope]])]
  , on "variables" [Respond (object ["variables" .= [variable]])]
  ]
  where
    frame =
      object
        [ "id" .= int 10
        , "name" .= String "Main.main"
        , "source" .= object ["path" .= (root </> "app" </> "Main.hs")]
        , "line" .= int 5
        , "column" .= int 3
        ]
    scope = object ["name" .= String "Locals", "variablesReference" .= int 1, "expensive" .= False]
    variable = object ["name" .= String "x", "type" .= String "Int", "value" .= String "3"]

-- | The stop that 'stopped' and 'stopSteps' give.
firstStop :: FilePath -> Stop
firstStop root =
  Stop
    { stopReason = "breakpoint"
    , stopException = Nothing
    , stopFrames = [Frame "Main.main" (Just (root </> "app" </> "Main.hs")) 5 3]
    , stopLocals = [Local "x" (Just "Int") (Just "3")]
    , stopValues = []
    , stopProblems = []
    }

int :: Int -> Value
int = Number . fromIntegral

-- | One field of the arguments of a request.
argument :: FromJSON a => Key -> Value -> Maybe a
argument key = parseMaybe (withObject "arguments" (.: key))

-- | The path and the lines of each @setBreakpoints@ request.
setRequests :: [(Text, Value)] -> [(Maybe FilePath, [Int])]
setRequests requests =
  [ (argument "source" arguments >>= argument "path", mapMaybe (argument "line") (fromMaybe [] (argument "breakpoints" arguments)))
  | ("setBreakpoints", arguments) <- requests
  ]

-- | What a scripted run gave.
data Scripted = Scripted
  { scriptedResult :: SnapshotResult
  , scriptedRequests :: [(Text, Value)]
  , scriptedReport :: [String]
  -- ^ What the peer reports. A list that is not empty means that the
  -- requests are not the requests of the script.
  }

-- | A request with short timeouts, so that a wrong script fails after a few
-- seconds, with the report of the peer. The load and the wait for a stop
-- take at most 5 s.
scriptedRequest :: FilePath -> RunRequest
scriptedRequest root = (defaultRequest root "app/Main.hs") {requestLoadTimeout = 5, requestStopTimeout = 5}

-- | Run a snapshot against the script. The change applies to 'scriptedRequest'.
-- The number is the stop limit.
runScripted :: FilePath -> (RunRequest -> RunRequest) -> Int -> Script -> IO Scripted
runScripted root change limit script =
  withPeer script $ \peer -> do
    result <- runSnapshotWith (peerConnector peer) (SnapshotRequest (change (scriptedRequest root)) limit)
    Scripted result <$> peerRequests peer <*> peerReport peer

-- | The answers for breakpoints of one file. Each breakpoint comes with the
-- replies of hdb to a request with only this breakpoint.
answersOf :: FilePath -> [(BreakpointSpec, [Maybe Int])] -> IO [BreakpointAnswer]
answersOf root breakpoints = do
  let script = startUp (setting (map snd breakpoints)) programReturns ++ [disconnected]
  scripted <- runScripted root (\r -> r {requestBreakpoints = map fst breakpoints}) 1 script
  scriptedReport scripted @?= []
  pure (map statusAnswer (resultBreakpoints (scriptedResult scripted)))

-- | A project folder with the files of the tests, and a folder @lib@ next to
-- it. The action gets the real path of the project folder.
withProject :: (FilePath -> IO a) -> IO a
withProject action =
  withSystemTempDirectory "mistnet-scripted" $ \tmp -> do
    base <- canonicalizePath tmp
    let root = base </> "proj"
    mapM_
      (\file -> createDirectoryIfMissing True (takeDirectory file) >> writeFile file "")
      [root </> "app" </> "Main.hs", base </> "lib" </> "Lib.hs"]
    action root
