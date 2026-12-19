{-# LANGUAGE OverloadedStrings #-}

-- | The core against a scripted DAP peer ("ScriptedPeer"). These tests need
-- no hdb. They cover paths that real hdb does not take on request, and they
-- check which requests mistnet sends, for a snapshot and for a session.
module ScriptedTests (scriptedTests) where

import Control.Exception (finally)
import Data.Aeson (FromJSON, Key, Value (..), object, withObject, (.:), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.Text (Text)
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
                         [ Respond Null
                         , Emit "output" (object ["category" .= String "stdout", "output" .= String "done\n"])
                         , Emit "terminated" Null
                         ]
                     , disconnected
                     ]
          scripted <- runScripted root (\r -> r {requestBreakpoints = [spec]}) 5 script
          scriptedReport scripted @?= []
          let result = scriptedResult scripted
          resultBreakpoints result @?= [BreakpointStatus spec (Verified (Just 5))]
          resultStops result @?= [firstStop root]
          resultOutput result @?= "done\n"
          resultEnd result @?= RunEnded (EndFinished Nothing)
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
          scripted <- runScripted link id 1 (startUp [] [Emit "terminated" Null] ++ [disconnected])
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
                    [ Emit "output" (object ["category" .= String "console", "output" .= String "cannot load\n"])
                    , Emit "terminated" Null
                    ]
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
          let script = startUp [] [Emit "exited" (object ["exitCode" .= int 3])] ++ [disconnected]
          scripted <- runScripted root (\r -> r {requestStopTimeout = 1}) 1 script
          scriptedReport scripted @?= []
          resultEnd (scriptedResult scripted) @?= RunEnded (EndFinished (Just 3))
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
                startUp [on "setBreakpoints" [breakpointReply False], on "setBreakpoints" [breakpointReply True]] [Emit "terminated" Null]
                  ++ [disconnected]
          scripted <- runScripted root (\r -> r {requestBreakpoints = [breakpointAt lib 5]}) 1 script
          scriptedReport scripted @?= []
          resultBreakpoints (scriptedResult scripted) @?= [BreakpointStatus (breakpointAt lib 5) (Verified (Just 5))]
          [argument "source" arguments >>= argument "path" | ("setBreakpoints", arguments) <- scriptedRequests scripted]
            @?= [Just lib, Just (root </> ".." </> "lib" </> "Lib.hs")]
    , testCase "a session steps to the end of the program" $
        withProject $ \root -> do
          let script = atFirstStop root ++ [on "continue" [Respond Null, Emit "terminated" Null], disconnected]
          withPeer script $ \peer -> do
            sessions <- newSessionsWith (peerConnector peer) 600
            flip finally (closeSessions sessions) $ do
              started <- startSession sessions (scriptedRequest root)
              started @?= Reply root (Started [] (OutcomeStop 1 (firstStop root)) "")
              moved <- stepSession sessions ResumeContinue
              moved @?= Reply root (Moved (OutcomeEnd (EndFinished Nothing)) "")
              after <- stepSession sessions ResumeContinue
              after @?= NoSession ExitEnded
            peerReport peer >>= (@?= [])
    , testCase "while the program runs, a session sends no request that needs a stop, and no disconnect" $
        withProject $ \root -> do
          -- No stop and no end: after the reply to configurationDone, the peer is silent.
          withPeer (startUp [] []) $ \peer -> do
            sessions <- newSessionsWith (peerConnector peer) 600
            flip finally (closeSessions sessions) $ do
              started <- startSession sessions ((scriptedRequest root) {requestStopTimeout = 1})
              started @?= Reply root (Started [] (OutcomeRunning 1) "")
              evaluated <- evaluateInSession sessions ["1 + 1"]
              evaluated @?= Reply root ProgramRuns
              set <- setSessionBreakpoints sessions [breakpointAt "app/Main.hs" 5]
              set @?= Reply root ProgramRuns
              ended <- endSession sessions
              ended @?= Reply root (EndedOnRequest "")
            peerReport peer >>= (@?= [])
    ]

-- | The requests of a run before the program starts, in the order of
-- mistnet: the breakpoint steps come between the exception breakpoints and
-- @configurationDone@. The actions go after the reply to @configurationDone@.
startUp :: [Step] -> [Action] -> [Step]
startUp breakpointSteps afterStart =
  [ on "initialize" [Respond (object [])]
  , on "launch" [Respond Null, Emit "initialized" Null]
  , on "setExceptionBreakpoints" [Respond (object [])]
  ]
    ++ breakpointSteps
    ++ [on "configurationDone" (Respond Null : afterStart)]

-- | A run without breakpoints, up to the first stop, and the requests that
-- mistnet sends at it.
atFirstStop :: FilePath -> [Step]
atFirstStop root = startUp [] [stopped] ++ stopSteps root

-- | The end of a run that sends @disconnect@.
disconnected :: Step
disconnected = on "disconnect" [Respond Null]

-- | The reply to a @setBreakpoints@ request with one breakpoint. A breakpoint
-- that is verified is at line 5.
breakpointReply :: Bool -> Action
breakpointReply verified =
  Respond (object ["breakpoints" .= [object (("verified" .= verified) : ["line" .= int 5 | verified])]])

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
