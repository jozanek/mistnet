{-# LANGUAGE OverloadedStrings #-}

-- | hdb cannot load the project. The peer sends what hdb sends then.
module HdbErrorTests (hdbErrorTests) where

import Data.Aeson (Value (Null, String), object, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Render (renderSnapshot)
import Mistnet.Run.Types
import Mistnet.Snapshot
import ScriptedPeer
import ScriptedTests
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

hdbErrorTests :: TestTree
hdbErrorTests =
  testGroup
    "hdb errors"
    [ testCase "the output of a failed cabal command comes as lines" $ do
        end <- endOfLaunch [Refuse (cradleError sampleStderr)]
        end
          @?= EndLoadFailed
            ( T.intercalate
                "\n"
                [ "Resolving dependencies..."
                , "Error: [Cabal-7107]"
                , "Could not resolve dependencies:"
                , "[__1] unknown package: no-such-package-xyz (dependency of nodep)"
                ]
            )
    , testCase "a message that is not a CradleError stays as it is" $
        staysAsItIs "the launch request has no entry file"
    , testCase "a CradleError with only command lines stays as it is" $
        staysAsItIs (cradleError "[\"Failed command: cabal v2-repl\",\"Process Environment:\"]")
    , testCase "a CradleError without output stays as it is" $
        staysAsItIs "CradleError {cradleErrorExitCode = ExitFailure 1}"
    , testCase "only GHC flags before a refused launch do not count as load output" $ do
        end <- endOfLaunch [output [] "libdir: /ghc -O0 -fbyte-code\n", Refuse "the launch request has no entry file"]
        end @?= EndFailed (ClientFailure (Failed "launch" (Just "the launch request has no entry file")))
    , testCase "a load without an error message gives hdb's messages, without the GHC flags and the program output" $ do
        end <-
          endOfLaunch
            [ output [] "libdir: /ghc -O0 -fbyte-code\n"
            , output ["category" .= String "stdout"] "from the program\n"
            , output ["category" .= String "console"] "app/Main.hs:3:1: error\n"
            , output [] "cannot load\n"
            , Emit "terminated" Null
            ]
        end @?= EndLoadFailed "app/Main.hs:3:1: error\ncannot load\n"
    , testCase "a refused launch after compiler errors keeps both the errors and the new reply message" $ do
        end <-
          endOfLaunch
            [ output [] "libdir: /ghc -O0 -fbyte-code\n"
            , output ["category" .= String "console"] "app/Main.hs:3:1: error: parse error\n"
            , Refuse "cannot load project"
            ]
        end @?= EndLoadFailed "app/Main.hs:3:1: error: parse error\ncannot load project"
    , testCase "a refused setExceptionBreakpoints after compiler errors adds a new line when needed" $ do
        result <-
          resultOfScript
            id
            [ on "initialize" [Respond (object [])]
            , on "launch" [Respond Null, Emit "initialized" Null]
            , on
                "setExceptionBreakpoints"
                [ output ["category" .= String "console"] "app/Main.hs:3:1: error: parse error"
                , Refuse "cannot load project"
                ]
            ]
        resultEnd result @?= RunEnded (EndLoadFailed "app/Main.hs:3:1: error: parse error\ncannot load project")
        renderSnapshot result
          @?= "End: hdb could not load the project. Its output:\n\
              \  app/Main.hs:3:1: error: parse error\n\
              \  cannot load project\n"
    , testCase "a refused setBreakpoints after compiler errors keeps the errors and the reply message" $ do
        end <-
          endOfScript
            (\r -> r {requestBreakpoints = [breakpointAt "app/Main.hs" 5]})
            [ on "initialize" [Respond (object [])]
            , on "launch" [Respond Null, Emit "initialized" Null]
            , on
                "setExceptionBreakpoints"
                [ output ["category" .= String "console"] "app/Main.hs:3:1: error\n"
                , Respond (object [])
                ]
            , on "setBreakpoints" [Refuse "cannot set breakpoints"]
            ]
        end @?= EndLoadFailed "app/Main.hs:3:1: error\ncannot set breakpoints"
    , testCase "an abort message in both an output event and the refused reply appears once" $ do
        let aborted = "Aborted debugger thread: ExitFailure 1"
        end <-
          endOfExceptionBreakpoints
            [ output ["category" .= String "console"] "app/Main.hs:3:1: error: [GHC-39999]\n"
            , output [] (aborted <> "\n")
            , Refuse aborted
            , Emit "terminated" Null
            ]
        end @?= EndLoadFailed ("app/Main.hs:3:1: error: [GHC-39999]\n" <> aborted <> "\n")
        -- Also when terminated comes before the refused reply, as in hdb pull request #403.
        endAfterTerminated <-
          endOfExceptionBreakpoints
            [ output ["category" .= String "console"] "app/Main.hs:3:1: error: [GHC-39999]\n"
            , output [] (aborted <> "\n")
            , Emit "terminated" Null
            , Refuse (aborted <> "\n")
            ]
        endAfterTerminated @?= EndLoadFailed ("app/Main.hs:3:1: error: [GHC-39999]\n" <> aborted <> "\n")
    , testCase "a refused set-up request with an empty or missing message keeps the compiler errors" $ do
        withEmpty <-
          endOfExceptionBreakpoints
            [ output ["category" .= String "console"] "app/Main.hs:3:1: error\n"
            , Refuse ""
            ]
        withEmpty @?= EndLoadFailed "app/Main.hs:3:1: error\n"
        withoutMessage <-
          endOfExceptionBreakpoints
            [ output ["category" .= String "console"] "app/Main.hs:3:1: error\n"
            , RefuseWithoutMessage
            ]
        withoutMessage @?= EndLoadFailed "app/Main.hs:3:1: error\n"
    ]
  where
    output fields text = Emit "output" (object (("output" .= String text) : fields))
    staysAsItIs message = do
      end <- endOfLaunch [Refuse message]
      end @?= EndFailed (ClientFailure (Failed "launch" (Just message)))

-- | The end of a run when hdb does these actions for the launch request.
-- The program does not start, so mistnet sends no request after it.
endOfLaunch :: [Action] -> IO End
endOfLaunch actions = endOfScript id [on "initialize" [Respond (object [])], on "launch" actions]

-- | The end of a run when hdb does these actions for setExceptionBreakpoints.
endOfExceptionBreakpoints :: [Action] -> IO End
endOfExceptionBreakpoints actions =
  endOfScript
    id
    [ on "initialize" [Respond (object [])]
    , on "launch" [Respond Null, Emit "initialized" Null]
    , on "setExceptionBreakpoints" actions
    ]

-- | The end of a run against a set-up script.
endOfScript :: (RunRequest -> RunRequest) -> Script -> IO End
endOfScript change script = do
  result <- resultOfScript change script
  case resultEnd result of
    RunEnded end -> pure end
    other -> assertFailure ("the run did not end by itself: " ++ show other)

resultOfScript :: (RunRequest -> RunRequest) -> Script -> IO SnapshotResult
resultOfScript change script =
  withProject $ \root -> do
    scripted <- runScripted root change 1 script
    scriptedReport scripted @?= []
    pure (scriptedResult scripted)

-- | The text of hdb's record, with the given list as @cradleErrorStderr@,
-- and the line that hdb adds after the record.
cradleError :: Text -> Text
cradleError stderrList =
  "CradleError {cradleErrorDependencies = [\"nodep.cabal\"], cradleErrorExitCode = ExitFailure 1, cradleErrorStderr = "
    <> stderrList
    <> ", cradleErrorLoadingFiles = [\"app/Main.hs\"]}\nFailed to get compiler options using hie-bios cradle"

-- | A Haskell list of strings, in the form of @show@. It has a quote and
-- new lines inside the strings, and one variable after the environment
-- header.
sampleStderr :: Text
sampleStderr =
  T.concat
    [ "[\"Failed to run cabal '--builddir=/x' v2-repl app/Main.hs all in directory \\\"/work/nodep\\\". Consult the logs.\","
    , "\"Failed command: cabal '--builddir=/x' v2-repl app/Main.hs all\","
    , "\"Resolving dependencies...\\n\","
    , "\"Error: [Cabal-7107]\\nCould not resolve dependencies:\\n[__1] unknown package: no-such-package-xyz (dependency of nodep)\\n\","
    , "\"\","
    , "\"Process Environment:\","
    , "\"HIE_BIOS_OUTPUT: /x/out\"]"
    ]
