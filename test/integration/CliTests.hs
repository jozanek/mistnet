{-# LANGUAGE OverloadedStrings #-}

-- | Run the CLI of mistnet as a child process (see "MistnetProcess").
module CliTests (cliTests) where

import Data.List (isInfixOf)
import MistnetProcess (mistnetProcess)
import System.Directory (makeAbsolute)
import System.Exit (ExitCode (..))
import System.Process (readCreateProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase, (@?=))

cliTests :: TestTree
cliTests =
  testGroup
    "CLI"
    [ testCase "the CLI prints the same text as the core" $ do
        root <- makeAbsolute "test/integration/programs/counter"
        (code, out, err) <-
          mistnet
            ["snapshot", "--project", root, "--break", "app/Main.hs:17", "--eval", "itemName item", "--eval", "doubled"]
        expected <- readFile "test/integration/golden/counter-breakpoint.txt"
        assertEqual ("stderr: " ++ err) ExitSuccess code
        out @?= expected
    , testCase "a wrong breakpoint is a usage error" $ do
        root <- makeAbsolute "test/integration/programs/counter"
        (code, out, err) <- mistnet ["snapshot", "--project", root, "--break", "app/Main.hs"]
        code @?= ExitFailure 2
        out @?= ""
        assertBool err ("cannot read the breakpoint" `isInfixOf` err)
    , testCase "an unknown flag is a usage error" $ do
        (code, _, _) <- mistnet ["snapshot", "--no-such-flag"]
        code @?= ExitFailure 2
    , testCase "a project that does not compile gives exit code 1" $ do
        root <- makeAbsolute "test/integration/programs/broken"
        (code, out, _) <- mistnet ["snapshot", "--project", root]
        code @?= ExitFailure 1
        assertBool out ("End: hdb could not load the project." `isInfixOf` out)
    ]

mistnet :: [String] -> IO (ExitCode, String, String)
mistnet arguments = do
  process <- mistnetProcess arguments
  readCreateProcessWithExitCode process ""
