{-# LANGUAGE OverloadedStrings #-}

module RenderTests (renderTests) where

import Data.ByteString.Lazy qualified as BL
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Mistnet.Render (renderBreakpointSpec, renderSessionReply, renderSnapshot)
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
        endLine (EndFinished (Just 1)) @?= "End: the program finished with exit code 1."
        endLine (EndFinished Nothing) @?= "End: the program finished."
        endLine (EndTimeout 60)
          @?= "End: the program did not stop or finish within 60 s. mistnet ended the session."
        endLine (EndFailed "cannot find hdb on PATH") @?= "End: mistnet failed: cannot find hdb on PATH"
    , testCase "a failed load has no line about the program output" $
        renderSnapshot (SnapshotResult "/work/demo" [] [] "" (EndLoadFailed "Error: x\nsecond line"))
          @?= "End: hdb could not load the project. Its output:\n  Error: x\n  second line\n"
    , testCase "a failed session without a stop has no line about the program output" $
        renderSnapshot (SnapshotResult "/work/demo" [] [] "" (EndFailed "cannot find hdb on PATH"))
          @?= "End: mistnet failed: cannot find hdb on PATH\n"
    , testCase "a program that ran without output says so" $
        renderSnapshot (SnapshotResult "/work/demo" [] [] "" (EndFinished Nothing))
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
            verified file line = BreakpointStatus (breakpointAt file line) True (Just line) Nothing
            unverified file line = BreakpointStatus (breakpointAt file line) False Nothing Nothing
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
        renderSnapshot (SnapshotResult "/work/demo" statuses [] "" (EndFinished Nothing))
    notVerified file =
      T.lines
        ( renderSnapshot
            (SnapshotResult "/work/demo" [BreakpointStatus (breakpointAt file 2) False Nothing Nothing] [] "" (EndFinished Nothing))
        )
        !! 1

sample :: SnapshotResult
sample =
  SnapshotResult
    { resultProjectRoot = "/work/demo"
    , resultBreakpoints =
        [ BreakpointStatus (breakpointAt "app/Main.hs" 17) True (Just 17) Nothing
        , BreakpointStatus (breakpointAt "app/Main.hs" 3) True (Just 5) Nothing
        , BreakpointStatus
            (BreakpointSpec "app/Main.hs" 40 (Just "n > 2") (Just 1))
            False
            Nothing
            (Just "no code at this line")
        ]
    , resultStops =
        [ Stop
            { stopReason = "breakpoint"
            , stopException = Nothing
            , stopFrames = [StackFrame 1 "Main.report" (Just "/work/demo/app/Main.hs") 17 3]
            , stopLocals = [Variable "item" (Just "Item") "_" True, Variable "doubled" (Just "Int") "6" False]
            , stopValues =
                [ ("itemName item", Right (EvaluateResult "\"apple\"" (Just "String")))
                ,
                  ( "x"
                  , Right
                      ( EvaluateResult
                          "boom\n\nHasCallStack backtrace:\n  error, called at /work/demo/app/Main.hs:4:23 in main:Main\n"
                          (Just "SomeException")
                      )
                  )
                ,
                  ( "y"
                  , Right (EvaluateResult "<interactive>:1:1: error: [GHC-88464]\n    Variable not in scope: y" (Just ""))
                  )
                , ("z", Left "hdb did not answer the evaluate request within 30 s")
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
            , stopProblems = ["hdb did not answer the scopes request within 30 s"]
            }
        ]
    , resultOutput = "start\napple: 6\n"
    , resultEnd = EndStopLimit
    }
