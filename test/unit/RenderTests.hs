{-# LANGUAGE OverloadedStrings #-}

module RenderTests (renderTests) where

import Data.ByteString.Lazy qualified as BL
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Mistnet.Render (renderSessionReply, renderSnapshot)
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
    , testCase "end lines" $ do
        endLine (RunEnded EndFinished) @?= "End: the program finished."
        endLine (RunEnded EndThrew)
          @?= "End: the program ended with an uncaught exception. The program output shows it."
        endLine (RunEnded (EndAborted "")) @?= "End: hdb ended the debug session before the program finished."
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
        renderSnapshot (SnapshotResult "/work/demo" [] [] [] "" (RunEnded (EndLoadFailed "Error: x\nsecond line")))
          @?= "End: hdb could not load the project. Its output:\n  Error: x\n  second line\n"
    , testCase "a failed session without a stop has no line about the program output" $
        renderSnapshot (SnapshotResult "/work/demo" [] [] [] "" (RunEnded (EndFailed (NoHdb (Just "/opt/hdb")))))
          @?= "End: mistnet failed: cannot find hdb at /opt/hdb\n"
    , testCase "a program that ran without output says so" $
        renderSnapshot (SnapshotResult "/work/demo" [] [] [] "" (RunEnded EndFinished))
          @?= "Program output: none\n\nEnd: the program finished.\n"
    , testCase "the text of each answer for a breakpoint" $
        mapM_
          ( \(answer, text) ->
              breakpointLines [BreakpointStatus (breakpointAt "app/Main.hs" 2) answer] @?= ["  app/Main.hs:2  " <> text]
          )
          [ (Verified (Just 2), "verified")
          , (Verified Nothing, "verified")
          , (Verified (Just 5), "verified, hdb moved it to line 5")
          ,
            ( Replaced ((breakpointAt "app/Main.hs" 2) {breakpointCondition = Just "n > 1"})
            , "not active: replaced by app/Main.hs:2 if n > 1 (hdb keeps one breakpoint for each place)"
            )
          , (NotVerified "no code at this line", "not verified: no code at this line")
          , (CannotStop Nothing, "not verified: hdb cannot stop at this line")
          ,
            ( CannotStop (Just TryAbsolutePath)
            , "not verified: hdb cannot stop at this line,\
              \ or hdb knows this file by another path. The file is outside the project folder:\
              \ try its absolute path"
            )
          ,
            ( CannotStop (Just TryCabalProjectPath)
            , "not verified: hdb cannot stop at this line,\
              \ or hdb knows this file by another path. The file is outside the project folder:\
              \ write the path as cabal.project writes the package, for example ../lib/src/Lib.hs"
            )
          , (NoAnswer, "not verified: hdb sent no answer for this breakpoint")
          , (SkipWithCondition, "not verified: hdb does not support skip together with if. Use only one of them")
          ]
    , testCase "the answers of a session while the program runs" $ do
        let stillRuns =
              "The program did not stop or finish within 60 s. It still runs, and the session is open.\
              \ Step to wait for a stop, or end the session.\n"
        session (Started [] (OutcomeRunning 60) [] "waiting\n") @?= "Program output:\n  waiting\n\n" <> stillRuns
        session (Moved (OutcomeRunning 60) [] "") @?= stillRuns
        session ProgramRuns
          @?= "The program runs, so there is no stop. Step to wait for a stop, or end the session.\n"
    , testCase "the answers of a session before the program starts" $ do
        let status = BreakpointStatus (breakpointAt "app/Main.hs" 13) (CannotStop Nothing)
            verified = BreakpointStatus (breakpointAt "app/Main.hs" 17) (Verified (Just 17))
            notStartedWarning =
              "\nThe program has not started. Without a verified breakpoint, a step can run it to the end.\n"
        session (Started [status] OutcomeNotStarted [] "")
          @?= "Breakpoints:\n  app/Main.hs:13  not verified: hdb cannot stop at this line\n\n\
              \hdb verified no breakpoint, so mistnet did not start the program.\
              \ The session is open.\
              \ Set breakpoints and step to start the program, or end the session.\n"
        session (BreakpointsSetBeforeStart [status])
          @?= "Breakpoints:\n  app/Main.hs:13  not verified: hdb cannot stop at this line\n" <> notStartedWarning
        session (BreakpointsSetBeforeStart []) @?= "Breakpoints: none\n" <> notStartedWarning
        session (BreakpointsSetBeforeStart [verified]) @?= "Breakpoints:\n  app/Main.hs:17  verified\n"
        session (BreakpointsSet [status])
          @?= "Breakpoints:\n  app/Main.hs:13  not verified: hdb cannot stop at this line\n"
        session ProgramNotStarted
          @?= "The program has not started, so there is no stop.\
              \ Set breakpoints and step to start the program, or end the session.\n"
        let lazyStop = Stop "breakpoint" Nothing [] [Local "x" (Just "Int") Nothing] [] []
        -- When the first stop comes on a step, it gets the note about _. Later stops do not.
        session (Moved (OutcomeStop 1 lazyStop) [] "")
          @?= "Stop 1: breakpoint\n  Stack: none\n  Locals:\n    x :: Int = _\n\n\
              \The session is open, and the program is stopped.\n\n\
              \Note: _ is a value that the program has not evaluated yet. Ask for an expression to evaluate it.\n"
        session (Moved (OutcomeStop 2 lazyStop) [] "")
          @?= "Stop 2: breakpoint\n  Stack: none\n  Locals:\n    x :: Int = _\n\n\
              \The session is open, and the program is stopped.\n"
    , testCase "the answers that end a session" $ do
        session (Moved (OutcomeEnd EndFinished) [] "done\n")
          @?= "New program output:\n  done\n\nEnd: the program finished.\nThe session is over.\n"
        session (Started [] (OutcomeEnd (EndLoadFailed "Error: x")) [] "")
          @?= "End: hdb could not load the project. Its output:\n  Error: x\nThe session is over.\n"
        let closed = ClientFailure (Closed ClosedByHdb)
            lastStop = Stop "breakpoint" Nothing [] [] [] [closed]
        session (Moved (OutcomeLastStop 2 lastStop (EndFailed closed)) [] "")
          @?= "Stop 2: breakpoint\n  Stack: none\n  Locals: none\n  Problem: hdb closed the connection\n\n\
              \End: mistnet failed: hdb closed the connection\nThe session is over.\n"
        session (EvaluatedLast [("x", Typed "1" "Int"), ("y", CouldNotEvaluate closed)] (EndFailed closed) "")
          @?= "Expressions:\n  x :: Int = 1\n  y: mistnet could not evaluate it: hdb closed the connection\n\
              \End: mistnet failed: hdb closed the connection\nThe session is over.\n"
        session (EvaluatedLast [] (EndAborted "Aborted debugger thread: boom\n\nsecond line\n") "")
          @?= "End: hdb ended the debug session before the program finished. Its last message:\n\
              \  Aborted debugger thread: boom\n\n  second line\nThe session is over.\n"
        session (EndedOnRequest [] "")
          @?= "End: mistnet ended the session. The program did not finish.\n"
        session (EndedOnRequest ["Variable not in scope: nope"] "")
          @?= "Breakpoint condition errors:\n  Variable not in scope: nope\n\n\
              \End: mistnet ended the session. The program did not finish.\n"
        let errors n = ["err " <> T.pack (show i) | i <- [1 .. n :: Int]]
        session (EndedOnRequest (errors 5) "")
          @?= "Breakpoint condition errors:\n  err 1\n  err 2\n  err 3\n  err 4\n  err 5\n\n\
              \End: mistnet ended the session. The program did not finish.\n"
        session (EndedOnRequest (errors 17) "")
          @?= "Breakpoint condition errors:\n  err 1\n  err 2\n  err 3\n  err 4\n  err 5\n  (and 12 more)\n\n\
              \End: mistnet ended the session. The program did not finish.\n"
        session (StartFailed (ExitFailed "hdb: permission denied"))
          @?= "End: mistnet failed: the session failed before its first stop: hdb: permission denied\n\
              \The session is over.\n"
        session (StartFailed ExitEnded)
          @?= "End: mistnet failed: the session stopped before its first stop\nThe session is over.\n"
    , testCase "a timeout of stackTrace during an evaluation gets no evaluate hint" $
        session (Evaluated [("x", CouldNotEvaluate (ClientFailure (NoReply "stackTrace" 30)))])
          @?= "Expressions:\n  x: mistnet could not evaluate it: hdb did not answer the stackTrace request within 30 s\n"
    , testCase "an expression that fails with an unknown runtime type gets a note" $ do
        let err =
              "<interactive>:1:1: error: [GHC-39999]\n\
              \    * No instance for `Show (t Id)' arising from a use of `show'\n\
              \      Cannot resolve unknown runtime type `t'\n\
              \      Use :print or :force to determine these types"
            skolemErr =
              "<interactive>:1:10: error: [GHC-25897]\n\
              \    * Couldn't match type `t' with `Set.Set'\n\
              \      Expected: Set.Set Id\n\
              \        Actual: t Id\n\
              \      `t' is an interactive-debugger skolem"
            note =
              "\nNote: GHC does not know a type that an expression needs.\
              \ Break in a caller where the type is known, or give the type from the source, not from Locals,\
              \ for example show (Unsafe.Coerce.unsafeCoerce ids :: Set.Set Id).\
              \ A wrong type can crash the program.\n"
            stop =
              Stop
                { stopReason = "breakpoint"
                , stopException = Nothing
                , stopFrames = []
                , stopLocals = [Local "n" (Just "Int") (Just "1")]
                , stopValues = [("show ids", Untyped err), ("Set.size ids", Untyped skolemErr)]
                , stopProblems = []
                }
        -- Two failures give one note, and without _ only the unknown-type note comes.
        assertEndsWith (renderSnapshot (SnapshotResult "/work/demo" [] [stop] [] "" StopLimit)) $
          "End: mistnet ended the session after 1 stop. The program did not finish.\n" <> note
        session (Evaluated [("show ids", Untyped err)])
          @?= "Expressions:\n  show ids: " <> T.replace "\n" "\n    " err <> "\n" <> note
        session (Evaluated [("Set.size ids", Untyped skolemErr)])
          @?= "Expressions:\n  Set.size ids: " <> T.replace "\n" "\n    " skolemErr <> "\n" <> note
        let closed = ClientFailure (Closed ClosedByHdb)
        session (EvaluatedLast [("show ids", Untyped err)] (EndFailed closed) "")
          @?= "Expressions:\n  show ids: "
            <> T.replace "\n" "\n    " err
            <> "\nEnd: mistnet failed: hdb closed the connection\nThe session is over.\n"
            <> note
        let lazyStop = stop {stopLocals = [Local "ids" (Just "Set Int") Nothing]}
        assertEndsWith (session (Started [] (OutcomeStop 1 lazyStop) [] "")) $
          "\nNote: _ is a value that the program has not evaluated yet. Ask for an expression to evaluate it.\n"
            <> note
        -- After a step, the note about _ is omitted, while the unknown-type note still comes.
        assertEndsWith (session (Moved (OutcomeStop 2 lazyStop) [] "")) $
          "The session is open, and the program is stopped.\n" <> note
        assertEndsWith (session (Moved (OutcomeLastStop 2 lazyStop (EndFailed closed)) [] "")) $
          "End: mistnet failed: hdb closed the connection\nThe session is over.\n" <> note
    , testCase "a value or a thrown exception with the unknown-type text gets no note" $
        session
          ( Evaluated
              [ ("msg", Typed "\"Cannot resolve unknown runtime type\"" "String")
              , ("boom", Threw "is an interactive-debugger skolem")
              , ("y", Untyped "<interactive>:1:1: error: Variable not in scope: y")
              ]
          )
          @?= "Expressions:\n\
              \  msg :: String = \"Cannot resolve unknown runtime type\"\n\
              \  boom: the evaluation threw an exception: is an interactive-debugger skolem\n\
              \  y: <interactive>:1:1: error: Variable not in scope: y\n"
    , testCase "a value longer than 2,000 characters is cut in Locals and Expressions" $ do
        let fit = T.replicate 2000 "a"
            long = T.replicate 43896 "b"
            kept = T.replicate 2000 "b"
            cutLine =
              "(cut: 2,000 of 43,896 characters. Ask for a part, for example take 500 (drop 2000 (show (EXPR))).)"
        session (Evaluated [("fit", Typed fit "String"), ("long", Typed long "String")])
          @?= "Expressions:\n  fit :: String = "
            <> fit
            <> "\n  long :: String = "
            <> kept
            <> "\n    "
            <> cutLine
            <> "\n"
        let stop =
              Stop
                { stopReason = "breakpoint"
                , stopException = Nothing
                , stopFrames = []
                , stopLocals = [Local "fit" (Just "String") (Just fit), Local "body" (Just "String") (Just long)]
                , stopValues = [("show xs", Typed (T.replicate 2001 "c") "String")]
                , stopProblems = []
                }
            cut2001 =
              "(cut: 2,000 of 2,001 characters. Ask for a part, for example take 500 (drop 2000 (show (EXPR))).)"
        renderSnapshot (SnapshotResult "/work/demo" [] [stop] [] "" StopLimit)
          @?= "Stop 1: breakpoint\n  Stack: none\n  Locals:\n    fit :: String = "
            <> fit
            <> "\n    body :: String = "
            <> kept
            <> "\n      "
            <> cutLine
            <> "\n  Expressions:\n    show xs :: String = "
            <> T.replicate 2000 "c"
            <> "\n      "
            <> cut2001
            <> "\n\nProgram output: none\n\n\
               \End: mistnet ended the session after 1 stop. The program did not finish.\n"
        -- Compiler errors and thrown exceptions are not values, so they stay in full.
        let longError = T.replicate 2100 "e"
        session (Evaluated [("bad", Untyped longError), ("boom", Threw longError)])
          @?= "Expressions:\n  bad: "
            <> longError
            <> "\n  boom: the evaluation threw an exception: "
            <> longError
            <> "\n"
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
    assertEndsWith actual suffix = T.takeEnd (T.length suffix) actual @?= suffix
    endLine end = last (T.lines (renderSnapshot sample {resultStops = [], resultEnd = end}))
    breakpointLines statuses =
      take (length statuses) . drop 1 . T.lines $
        renderSnapshot (SnapshotResult "/work/demo" statuses [] [] "" (RunEnded EndFinished))

sample :: SnapshotResult
sample =
  SnapshotResult
    { resultProjectRoot = "/work/demo"
    , resultBreakpoints =
        [ BreakpointStatus (breakpointAt "app/Main.hs" 17) (Verified (Just 17))
        , BreakpointStatus (breakpointAt "app/Main.hs" 3) (Verified (Just 5))
        , BreakpointStatus
            (BreakpointSpec "app/Main.hs" 40 (Just "n > 2") (Just 1))
            (NotVerified "no code at this line")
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
                ,
                  ( "show ids"
                  , Untyped
                      "<interactive>:1:1: error: [GHC-39999]\n\
                      \    * No instance for `Show (t Id)' arising from a use of `show'\n\
                      \      Cannot resolve unknown runtime type `t'\n\
                      \      Use :print or :force to determine these types"
                  )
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
    , resultConditionErrors = []
    , resultOutput = "start\napple: 6\n"
    , resultEnd = StopLimit
    }
