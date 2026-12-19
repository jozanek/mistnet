{-# LANGUAGE OverloadedStrings #-}

module RenderTests (renderTests) where

import Data.ByteString.Lazy qualified as BL
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Mistnet.Render (renderBreakpointSpec, renderSessionReply, renderSnapshot)
import Mistnet.Run.Types
import Mistnet.Session
import Mistnet.Snapshot
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit (testCase, (@?=))

renderTests :: TestTree
renderTests =
  testGroup
    "Render"
    [ goldenVsString "a snapshot with two stops" "test/unit/golden/render.txt" $
        pure (BL.fromStrict (TE.encodeUtf8 (renderSnapshot sample)))
    , testCase "breakpoint syntax" $
        renderBreakpointSpec (BreakpointSpec "src/X.hs" 10 (Just "n > 2") (Just 3))
          @?= "src/X.hs:10 skip 3 if n > 2"
    , testCase "end lines" $ do
        endLine (RunEnded (EndFinished (Just 1))) @?= "End: the program finished with exit code 1."
        endLine (RunEnded (EndFinished Nothing)) @?= "End: the program finished."
        endLine (StopTimeout 60)
          @?= "End: the program did not stop or finish within 60 s. mistnet ended the session."
        endLine (RunEnded (EndFailed (NoHdb (Just "/opt/hdb")))) @?= "End: mistnet failed: cannot find hdb at /opt/hdb"
    , testCase "the text of each failure" $
        mapM_
          (\(failure, text) -> endLine (RunEnded (EndFailed failure)) @?= "End: mistnet failed: " <> text)
          [ (NoHdb Nothing, "cannot find hdb on PATH. Install hdb 0.15.0.0, or give the path to hdb.")
          , (NoConnection HdbExited, "hdb exited before it accepted a connection")
          , (NoConnection (NotAccepted 30), "hdb did not accept a connection within 30 s")
          , (LoadTimeout 300, "hdb did not finish loading the project within 300 s")
          , (UnreadableReply "setBreakpoints" "key not found", "cannot read the reply to setBreakpoints: key not found")
          , (UnreadableStoppedEvent "key not found", "cannot read the stopped event: key not found")
          , (NoThread, "hdb did not say which thread stopped, so mistnet cannot go on")
          , (ClientFailure (NoReply "stackTrace" 30), "hdb did not answer the stackTrace request within 30 s")
          , (ClientFailure (NoEvent 60), "hdb sent no event within 60 s")
          , (ClientFailure (Closed (SendFailed "broken pipe")), "sending to hdb failed: broken pipe")
          , (ClientFailure (Closed (ReadFailed "reset")), "reading from hdb failed: reset")
          , (ClientFailure (Closed (BadHeader "no length")), "bad DAP header from hdb: no length")
          , (ClientFailure (Closed (BadMessage "not JSON")), "bad DAP message from hdb: not JSON")
          , (ClientFailure (Closed ClosedByHdb), "hdb closed the connection")
          , (ClientFailure Ended, "the debug session ended")
          , (ClientFailure (Failed "next" (Just "no thread")), "hdb could not do next: no thread")
          , (ClientFailure (Failed "next" Nothing), "hdb could not do next: no message")
          ]
    , testCase "a failed load has no line about the program output" $
        renderSnapshot (SnapshotResult "/work/demo" [] [] "" (RunEnded (EndLoadFailed "Error: x\nsecond line")))
          @?= "End: hdb could not load the project. Its output:\n  Error: x\n  second line\n"
    , testCase "a failed session without a stop has no line about the program output" $
        renderSnapshot (SnapshotResult "/work/demo" [] [] "" (RunEnded (EndFailed (NoHdb (Just "/opt/hdb")))))
          @?= "End: mistnet failed: cannot find hdb at /opt/hdb\n"
    , testCase "a program that ran without output says so" $
        renderSnapshot (SnapshotResult "/work/demo" [] [] "" (RunEnded (EndFinished Nothing)))
          @?= "Program output: none\n\nEnd: the program finished.\n"
    , testCase "a breakpoint that is not verified, in a file outside the project folder, gets a hint" $ do
        notVerified "app/Main.hs" @?= "  app/Main.hs:2  not verified: hdb cannot stop at this line"
        notVerified "../lib/src/Lib.hs"
          @?= "  ../lib/src/Lib.hs:2  not verified: hdb cannot stop at this line,\
              \ or hdb knows this file by another path. The file is outside the project folder:\
              \ try its absolute path"
        notVerified "/work/lib/src/Lib.hs"
          @?= "  /work/lib/src/Lib.hs:2  not verified: hdb cannot stop at this line,\
              \ or hdb knows this file by another path. The file is outside the project folder:\
              \ write the path as cabal.project writes the package, for example ../lib/src/Lib.hs"
    , testCase "a breakpoint that is not verified gets no hint when hdb verified another one in the same file" $ do
        let lib = "/work/lib/src/Lib.hs"
            verified file line = BreakpointStatus (breakpointAt file line) (Verified (Just line))
            unverified file line = BreakpointStatus (breakpointAt file line) (NotVerified Nothing)
        breakpointLines [verified lib 4, unverified lib 2]
          @?= [ "  /work/lib/src/Lib.hs:4  verified"
              , "  /work/lib/src/Lib.hs:2  not verified: hdb cannot stop at this line"
              ]
        breakpointLines [verified lib 4, unverified "/work/lib/src/Other.hs" 2]
          @?= [ "  /work/lib/src/Lib.hs:4  verified"
              , "  /work/lib/src/Other.hs:2  not verified: hdb cannot stop at this line,\
                \ or hdb knows this file by another path. The file is outside the project folder:\
                \ write the path as cabal.project writes the package, for example ../lib/src/Lib.hs"
              ]
    , testCase "a breakpoint without an answer from hdb says so" $
        breakpointLines [BreakpointStatus (breakpointAt "app/Main.hs" 9) NoAnswer]
          @?= ["  app/Main.hs:9  not verified: hdb sent no answer for this breakpoint"]
    , testCase "the answers of a session while the program runs" $ do
        let stillRuns =
              "The program did not stop or finish within 60 s. It still runs, and the session is open.\
              \ Step to wait for a stop, or end the session.\n"
        session (Started [] (OutcomeRunning 60) "waiting\n") @?= "Program output:\n  waiting\n\n" <> stillRuns
        session (Moved (OutcomeRunning 60) "") @?= stillRuns
        session ProgramRuns
          @?= "The program runs, so there is no stop. Step to wait for a stop, or end the session.\n"
    , testCase "the answers that end a session" $ do
        session (Moved (OutcomeEnd (EndFinished (Just 0))) "done\n")
          @?= "New program output:\n  done\n\nEnd: the program finished with exit code 0.\nThe session is over.\n"
        session (Started [] (OutcomeEnd (EndLoadFailed "Error: x")) "")
          @?= "End: hdb could not load the project. Its output:\n  Error: x\nThe session is over.\n"
        session (EndedOnRequest "")
          @?= "End: mistnet ended the session. The program did not finish.\n"
        session (StartFailed (ExitFailed "hdb: permission denied"))
          @?= "End: mistnet failed: the session failed before its first stop: hdb: permission denied\n\
              \The session is over.\n"
        session (StartFailed ExitEnded)
          @?= "End: mistnet failed: the session stopped before its first stop\nThe session is over.\n"
    , testCase "a session without breakpoints says so" $
        session (BreakpointsSet []) @?= "Breakpoints: none\n"
    , testCase "a call without an open session says how the last session ended" $ do
        renderSessionReply (NoSession ExitEnded) @?= "There is no open session. Start a session first.\n"
        renderSessionReply (NoSession (ExitIdle 600))
          @?= "There is no open session. The last session ended after 10 minutes without a call.\
              \ Start a new session.\n"
        renderSessionReply (NoSession (ExitIdle 90))
          @?= "There is no open session. The last session ended after 90 seconds without a call.\
              \ Start a new session.\n"
        renderSessionReply (NoSession (ExitFailed "hdb: permission denied"))
          @?= "There is no open session. The last session failed: hdb: permission denied.\
              \ Start a new session.\n"
    ]
  where
    session = renderSessionReply . Reply "/work/demo"
    endLine end = last (T.lines (renderSnapshot sample {resultStops = [], resultEnd = end}))
    breakpointLines statuses =
      take (length statuses) . drop 1 . T.lines $
        renderSnapshot (SnapshotResult "/work/demo" statuses [] "" (RunEnded (EndFinished Nothing)))
    notVerified file =
      T.lines
        ( renderSnapshot
            ( SnapshotResult
                "/work/demo"
                [BreakpointStatus (breakpointAt file 2) (NotVerified Nothing)]
                []
                ""
                (RunEnded (EndFinished Nothing))
            )
        )
        !! 1

sample :: SnapshotResult
sample =
  SnapshotResult
    { resultProjectRoot = "/work/demo"
    , resultBreakpoints =
        [ BreakpointStatus (breakpointAt "app/Main.hs" 17) (Verified (Just 17))
        , BreakpointStatus (breakpointAt "app/Main.hs" 3) (Verified (Just 5))
        , BreakpointStatus
            (BreakpointSpec "app/Main.hs" 40 (Just "n > 2") (Just 1))
            (NotVerified (Just "no code at this line"))
        ]
    , resultStops =
        [ Stop
            { stopReason = "breakpoint"
            , stopException = Nothing
            , stopFrames = [Frame "Main.report" (Just "/work/demo/app/Main.hs") 17 3]
            , stopLocals = [Local "item" (Just "Item") Nothing, Local "doubled" (Just "Int") (Just "6")]
            , stopValues =
                [ ("itemName item", Typed "\"apple\"" "String")
                ,
                  ( "x"
                  , Threw "boom\n\nHasCallStack backtrace:\n  error, called at /work/demo/app/Main.hs:4:23 in main:Main\n"
                  )
                , ("y", Untyped "<interactive>:1:1: error: [GHC-88464]\n    Variable not in scope: y")
                , ("z", CouldNotEvaluate (ClientFailure (NoReply "evaluate" 30)))
                ]
            , stopProblems = []
            }
        , Stop
            { stopReason = "exception"
            , stopException =
                Just
                  ( ExceptionInfo
                      "ErrorCall"
                      (Just "Prelude.head: empty list")
                      (Just "HasCallStack backtrace:\n  head, called at /work/demo/app/Main.hs:9:16 in main:Main")
                  )
            , stopFrames = []
            , stopLocals = []
            , stopValues = []
            , stopProblems = [ClientFailure (NoReply "scopes" 30)]
            }
        ]
    , resultOutput = "start\napple: 6\n"
    , resultEnd = StopLimit
    }
