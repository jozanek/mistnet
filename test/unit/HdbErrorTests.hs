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
        let output fields text = Emit "output" (object (("output" .= String text) : fields))
        end <-
          endOfLaunch
            [ output [] "libdir: /ghc -O0 -fbyte-code\n"
            , output ["category" .= String "stdout"] "from the program\n"
            , output ["category" .= String "console"] "app/Main.hs:3:1: error\n"
            , output [] "cannot load\n"
            , Emit "terminated" Null
            ]
        end @?= EndLoadFailed "app/Main.hs:3:1: error\ncannot load\n"
    ]
  where
    staysAsItIs message = do
      end <- endOfLaunch [Refuse message]
      end @?= EndFailed (ClientFailure (Failed "launch" (Just message)))

-- | The end of a run when hdb does these actions for the launch request.
-- The program does not start, so mistnet sends no request after it.
endOfLaunch :: [Action] -> IO End
endOfLaunch actions =
  withProject $ \root -> do
    scripted <- runScripted root id 1 [on "initialize" [Respond (object [])], on "launch" actions]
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
