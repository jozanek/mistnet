{-# LANGUAGE OverloadedStrings #-}

module HdbErrorTests (hdbErrorTests) where

import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Dap.Client (cradleErrorOutput)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

hdbErrorTests :: TestTree
hdbErrorTests =
  testGroup
    "hdb errors"
    [ testCase "the output of a failed cabal command comes as lines" $
        cradleErrorOutput (cradleError sampleStderr)
          @?= Just
            ( T.intercalate
                "\n"
                [ "Resolving dependencies..."
                , "Error: [Cabal-7107]"
                , "Could not resolve dependencies:"
                , "[__1] unknown package: no-such-package-xyz (dependency of nodep)"
                ]
            )
    , testCase "a message that is not a CradleError stays as it is" $
        cradleErrorOutput "the launch request has no entry file" @?= Nothing
    , testCase "a CradleError with only command lines stays as it is" $
        cradleErrorOutput (cradleError "[\"Failed command: cabal v2-repl\",\"Process Environment:\"]")
          @?= Nothing
    , testCase "a CradleError without output stays as it is" $
        cradleErrorOutput "CradleError {cradleErrorExitCode = ExitFailure 1}" @?= Nothing
    ]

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
