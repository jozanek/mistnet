{-# LANGUAGE OverloadedStrings #-}

-- | hdb cannot load the project. The peer sends what hdb sends then.
module HdbErrorTests (hdbErrorTests) where

import Data.Aeson (Value (Null, String), object, (.=))
import Data.Text (Text)
import Data.Text qualified as T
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
    , testCase "a refused set-up request after terminated still gives hdb's messages" $ do
        let aborted = "Aborted debugger thread: Failed to compile and load user project."
        end <-
          endOfScript
            id
            [ on "initialize" [Respond (object [])]
            , on "launch" [Respond Null, Emit "initialized" Null]
            , on
                "setExceptionBreakpoints"
                [ output [] "app/Main.hs:4:18: error: [GHC-39999]\n"
                , output ["category" .= String "console"] (aborted <> "\n")
                , Emit "terminated" Null
                , Refuse aborted
                ]
            ]
        end @?= EndLoadFailed ("app/Main.hs:4:18: error: [GHC-39999]\n" <> aborted <> "\n")
    , testCase "a closed connection after terminated during the load still gives hdb's messages" $ do
        end <-
          endOfScript
            id
            [ on "initialize" [Respond (object [])]
            , on "launch" [Respond Null, Emit "initialized" Null]
            , on
                "setExceptionBreakpoints"
                [ output [] "app/Main.hs:4:18: error: [GHC-39999]\n"
                , Emit "terminated" Null
                , Hangup
                ]
            ]
        end @?= EndLoadFailed "app/Main.hs:4:18: error: [GHC-39999]\n"
    , testCase "a refused setBreakpoints after a good load is not a failed load" $ do
        end <-
          endOfScript
            (\r -> r {requestBreakpoints = [breakpointAt "app/Main.hs" 5]})
            [ on "initialize" [Respond (object [])]
            , on "launch" [Respond Null, Emit "initialized" Null]
            , on
                "setExceptionBreakpoints"
                [ output [] "Session setup with hie-bios was successful.\n"
                , output [] "[1 of 2] Compiling Main ( app/Main.hs, interpreted )\n"
                , Respond (object [])
                ]
            , on "setBreakpoints" [Refuse "cannot set breakpoints"]
            ]
        end @?= EndFailed (ClientFailure (Failed "setBreakpoints" (Just "cannot set breakpoints")))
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

-- | The end of a run against a set-up script.
endOfScript :: (RunRequest -> RunRequest) -> Script -> IO End
endOfScript change script =
  withProject $ \root -> do
    scripted <- runScripted root change 1 script
    scriptedReport scripted @?= []
    case resultEnd (scriptedResult scripted) of
      RunEnded end -> pure end
      other -> assertFailure ("the run did not end by itself: " ++ show other)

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
