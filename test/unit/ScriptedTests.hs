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
                startUp (on "setBreakpoints" [breakpointReply True] : locations [Just 5]) [stopped]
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
                startUp
                  ([on "setBreakpoints" [breakpointReply False], on "setBreakpoints" [breakpointReply True]] ++ locations [Just 5])
                  [Emit "terminated" Null]
                  ++ [disconnected]
          scripted <- runScripted root (\r -> r {requestBreakpoints = [breakpointAt lib 5]}) 1 script
          scriptedReport scripted @?= []
          resultBreakpoints (scriptedResult scripted) @?= [BreakpointStatus (breakpointAt lib 5) (Verified (Just 5))]
          [argument "source" arguments >>= argument "path" | ("setBreakpoints", arguments) <- scriptedRequests scripted]
            @?= [Just lib, Just (root </> ".." </> "lib" </> "Lib.hs")]
          -- The locations are for the path that hdb verified.
          locationRequests (scriptedRequests scripted) @?= [(Just (root </> ".." </> "lib" </> "Lib.hs"), Just 5)]
    , testCase "breakpoints of one file, written in three ways, go in one request" $
        withProject $ \root -> do
          let absolute = root </> "app" </> "Main.hs"
              specs = [breakpointAt "app/Main.hs" 7, breakpointAt absolute 17, breakpointAt "app/../app/Main.hs" 9]
              script =
                startUp
                  (on "setBreakpoints" [Respond (breakpointsAt [7, 17, 9])] : locations [Just 7, Just 17, Just 9])
                  [Emit "terminated" Null]
                  ++ [disconnected]
          scripted <- runScripted root (\r -> r {requestBreakpoints = specs}) 1 script
          scriptedReport scripted @?= []
          resultBreakpoints (scriptedResult scripted)
            @?= [ BreakpointStatus (breakpointAt "app/Main.hs" 7) (Verified (Just 7))
                , BreakpointStatus (breakpointAt absolute 17) (Verified (Just 17))
                , BreakpointStatus (breakpointAt "app/../app/Main.hs" 9) (Verified (Just 9))
                ]
          breakpointCounts (scriptedRequests scripted) @?= [Just 3]
          map snd (locationRequests (scriptedRequests scripted)) @?= [Just 7, Just 17, Just 9]
    , testCase "a breakpoint in a file outside the project folder that hdb never verifies gets a hint" $
        withProject $ \root -> do
          let lib = takeDirectory root </> "lib" </> "Lib.hs"
              -- mistnet keeps the first reply: the second one has a message.
              second = Respond (object ["breakpoints" .= [object ["verified" .= False, "message" .= String "other"]]])
              script =
                startUp
                  ([on "setBreakpoints" [breakpointReply False], on "setBreakpoints" [second]] ++ locations [Nothing])
                  [Emit "terminated" Null]
                  ++ [disconnected]
          scripted <- runScripted root (\r -> r {requestBreakpoints = [breakpointAt lib 5]}) 1 script
          scriptedReport scripted @?= []
          resultBreakpoints (scriptedResult scripted)
            @?= [BreakpointStatus (breakpointAt lib 5) (CannotStop (Just TryCabalProjectPath))]
          -- The locations are for the path of the reply that mistnet keeps: the first one.
          locationRequests (scriptedRequests scripted) @?= [(Just lib, Just 5)]
    , testGroup
        "the replies of hdb for breakpoints at lines with several places to stop, or with no code"
        [ testCase name $
            withProject $ \root -> do
              answers <- answersOf root breakpoints replies
              answers @?= expected
        | (name, breakpoints, replies, expected) <-
            [
              ( "a line with three places to stop does not move the next breakpoint"
              , [(12, Just 12), (5, Just 5)]
              , [Just 12, Just 12, Just 12, Just 5]
              , [Verified (Just 12), Verified (Just 5)]
              )
            ,
              ( "a line without code after a line with three places to stop"
              , [(12, Just 12), (40, Nothing)]
              , [Just 12, Just 12, Just 12, Nothing]
              , [Verified (Just 12), CannotStop Nothing]
              )
            ,
              ( "a line with dead code gets no reply, and the next line gets its own"
              , [(11, Just 11), (40, Nothing)]
              , [Nothing]
              , [NoAnswer, CannotStop Nothing]
              )
            ]
        ]
    , testCase "hdb refuses breakpointLocations: mistnet cannot tell the answers apart" $
        withProject $ \root -> do
          let script =
                startUp
                  [ on "setBreakpoints" [Respond (breakpointsReply [Just 5, Just 6])]
                  , on "breakpointLocations" [Refuse "not supported"]
                  , on "breakpointLocations" [Refuse "not supported"]
                  ]
                  [Emit "terminated" Null]
                  ++ [disconnected]
              specs = [breakpointAt "app/Main.hs" 5, breakpointAt "app/Main.hs" 6]
          scripted <- runScripted root (\r -> r {requestBreakpoints = specs}) 1 script
          scriptedReport scripted @?= []
          map statusAnswer (resultBreakpoints (scriptedResult scripted)) @?= [Unmatched, Unmatched]
          resultEnd (scriptedResult scripted) @?= RunEnded (EndFinished Nothing)
    , testCase "replies of hdb that do not fit the lines of the breakpoints: mistnet cannot tell the answers apart" $
        withProject $ \root -> do
          -- The second reply is left over.
          answers <- answersOf root [(5, Just 5)] [Just 5, Nothing]
          answers @?= [Unmatched]
    , testCase "a session removes the old breakpoints before it sets the new ones" $
        withProject $ \root -> do
          let main = root </> "app" </> "Main.hs"
              lib = takeDirectory root </> "lib" </> "Lib.hs"
              script =
                startUp (on "setBreakpoints" [breakpointReply True] : locations [Just 5]) [stopped]
                  ++ stopSteps root
                  ++ [ on "setBreakpoints" [Respond (breakpointsAt [])]
                     , on "setBreakpoints" [Respond (breakpointsAt [9])]
                     ]
                  ++ locations [Just 9]
                  ++ [disconnected]
          withPeer script $ \peer -> do
            sessions <- newSessionsWith (peerConnector peer) 600
            flip finally (closeSessions sessions) $ do
              started <- startSession sessions ((scriptedRequest root) {requestBreakpoints = [breakpointAt "app/Main.hs" 5]})
              started
                @?= Reply root (Started [BreakpointStatus (breakpointAt "app/Main.hs" 5) (Verified (Just 5))] (OutcomeStop 1 (firstStop root)) "")
              set <- setSessionBreakpoints sessions [breakpointAt lib 9]
              set @?= Reply root (BreakpointsSet [BreakpointStatus (breakpointAt lib 9) (Verified (Just 9))])
              _ <- endSession sessions
              pure ()
            peerReport peer >>= (@?= [])
            requests <- peerRequests peer
            -- The first request sets one breakpoint, the second removes it,
            -- and the third sets the new one in another file. In the same
            -- file, the new request alone would replace the old breakpoint.
            breakpointCounts requests @?= [Just 1, Just 0, Just 1]
            [argument "source" arguments >>= argument "path" | ("setBreakpoints", arguments) <- requests]
              @?= [Just main, Just main, Just lib]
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
breakpointReply verified = Respond (breakpointsReply [if verified then Just 5 else Nothing])

-- | The body of the reply to a @setBreakpoints@ request: a verified
-- breakpoint at each line.
breakpointsAt :: [Int] -> Value
breakpointsAt = breakpointsReply . map Just

-- | The body of the reply to a @setBreakpoints@ request with one reply for
-- each element: a verified breakpoint at the line, or, for 'Nothing', a
-- breakpoint that is not verified and has no line.
breakpointsReply :: [Maybe Int] -> Value
breakpointsReply replies = object ["breakpoints" .= map reply replies]
  where
    reply = maybe (object ["verified" .= False]) (\line -> object ["verified" .= True, "line" .= int line])

-- | The @breakpointLocations@ requests of one file, one for each breakpoint,
-- in the order of the breakpoints. A location is the line where hdb can
-- stop. A line without code has none.
locations :: [Maybe Int] -> [Step]
locations found = [on "breakpointLocations" [location line] | line <- found]
  where
    location line = Respond (object ["breakpoints" .= [object ["line" .= int l] | Just l <- [line]]])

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

-- | The path and the line of each @breakpointLocations@ request.
locationRequests :: [(Text, Value)] -> [(Maybe FilePath, Maybe Int)]
locationRequests requests =
  [ (argument "source" arguments >>= argument "path", argument "line" arguments)
  | ("breakpointLocations", arguments) <- requests
  ]

-- | The number of breakpoints in each @setBreakpoints@ request.
breakpointCounts :: [(Text, Value)] -> [Maybe Int]
breakpointCounts requests =
  [length <$> (argument "breakpoints" arguments :: Maybe [Value]) | ("setBreakpoints", arguments) <- requests]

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

-- | The answers for breakpoints in @app/Main.hs@. Each breakpoint has its
-- line and the location that the peer gives for it ('locations'). The peer
-- gives these replies to the @setBreakpoints@ request (see
-- 'breakpointsReply'). The test checks the lines of the
-- @breakpointLocations@ requests.
answersOf :: FilePath -> [(Int, Maybe Int)] -> [Maybe Int] -> IO [BreakpointAnswer]
answersOf root breakpoints replies = do
  let script =
        startUp
          (on "setBreakpoints" [Respond (breakpointsReply replies)] : locations (map snd breakpoints))
          [Emit "terminated" Null]
          ++ [disconnected]
      specs = [breakpointAt "app/Main.hs" line | (line, _) <- breakpoints]
  scripted <- runScripted root (\r -> r {requestBreakpoints = specs}) 1 script
  scriptedReport scripted @?= []
  map snd (locationRequests (scriptedRequests scripted)) @?= map (Just . fst) breakpoints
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
