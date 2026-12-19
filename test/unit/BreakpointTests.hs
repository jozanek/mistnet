{-# LANGUAGE OverloadedStrings #-}

-- | The syntax and the paths of breakpoints, and the hint for a file outside
-- the project folder. The requests are in "ScriptedTests".
module BreakpointTests (breakpointTests) where

import Data.Either (isLeft)
import Mistnet.Breakpoints
import Mistnet.Run.Types
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

breakpointTests :: TestTree
breakpointTests =
  testGroup
    "Breakpoints"
    [ testCase "a plain breakpoint" $
        parseBreakpointSpec "src/Main.hs:12" @?= Right (breakpointAt "src/Main.hs" 12)
    , testCase "a breakpoint with skip and condition" $
        parseBreakpointSpec "  src/Main.hs:12 skip 2 if n > 3 && even n "
          @?= Right (BreakpointSpec "src/Main.hs" 12 (Just "n > 3 && even n") (Just 2))
    , testCase "a condition with a colon" $
        parseBreakpointSpec "app/Main.hs:25 if name x == \"a:b\""
          @?= Right (BreakpointSpec "app/Main.hs" 25 (Just "name x == \"a:b\"") Nothing)
    , testCase "the syntax of a breakpoint" $
        renderBreakpointSpec (BreakpointSpec "src/X.hs" 10 (Just "n > 2") (Just 3))
          @?= "src/X.hs:10 skip 3 if n > 2"
    , testCase "the text of a breakpoint reads back" $ do
        let spec = BreakpointSpec "src/X.hs" 7 (Just "x > 1") (Just 4)
        parseBreakpointSpec (renderBreakpointSpec spec) @?= Right spec
    , testCase "wrong breakpoints" $
        mapM_
          (\text -> assertBool (show text) (isLeft (parseBreakpointSpec text)))
          [ "src/Main.hs"
          , "src/Main.hs:"
          , "src/Main.hs:0"
          , "src/Main.hs:x"
          , ":12"
          , "src/Main.hs:12 skip"
          , "src/Main.hs:12 skip x"
          , "src/Main.hs:12 if"
          , "src/Main.hs:12 when x"
          ]
    , testCase "a path that is relative or inside the project folder has no second form" $ do
        pathThroughProject "/w/proj" "src/A.hs" @?= Nothing
        pathThroughProject "/w/proj" "../lib/src/Lib.hs" @?= Nothing
        pathThroughProject "/w/proj" "/w/proj/src/A.hs" @?= Nothing
    , testCase "an absolute path next to the project folder gets .." $
        pathThroughProject "/w/proj" "/w/lib/src/Lib.hs" @?= Just "/w/proj/../lib/src/Lib.hs"
    , testCase "an absolute path further away gets more .." $
        pathThroughProject "/w/a/proj" "/w/other/lib/Lib.hs" @?= Just "/w/a/proj/../../other/lib/Lib.hs"
    , testCase "a folder with the same start is not inside the project folder" $
        pathThroughProject "/w/proj" "/w/project2/A.hs" @?= Just "/w/proj/../project2/A.hs"
    , testCase "the path as the user wrote it comes first" $ do
        relative <- breakpointPaths "/w/proj" "src/A.hs"
        relative @?= ["/w/proj/src/A.hs"]
        inside <- breakpointPaths "/w/proj" "/w/proj/src/A.hs"
        inside @?= ["/w/proj/src/A.hs"]
        outside <- breakpointPaths "/w/proj" "/w/lib/src/Lib.hs"
        outside @?= ["/w/lib/src/Lib.hs", "/w/proj/../lib/src/Lib.hs"]
    , testCase "which files are outside the project folder" $ do
        outsideProject "/w/proj" "src/A.hs" @?= False
        outsideProject "/w/proj" "/w/proj/src/A.hs" @?= False
        outsideProject "/w/proj" "../lib/src/Lib.hs" @?= True
        outsideProject "/w/proj" "/w/project2/A.hs" @?= True
    , testCase "a breakpoint that is not verified, in a file outside the project folder, gets a hint" $ do
        answersFor [unverified "app/Main.hs" 2] @?= [CannotStop Nothing]
        answersFor [unverified "../lib/src/Lib.hs" 2] @?= [CannotStop (Just TryAbsolutePath)]
        answersFor [unverified "/work/lib/src/Lib.hs" 2] @?= [CannotStop (Just TryCabalProjectPath)]
    , testCase "a breakpoint that is not verified gets no hint when hdb verified another one in the same file" $ do
        let lib = "/work/lib/src/Lib.hs"
        answersFor [verified lib 4, unverified lib 2] @?= [Verified (Just 4), CannotStop Nothing]
        answersFor [verified lib 4, unverified "/work/lib/src/Other.hs" 2]
          @?= [Verified (Just 4), CannotStop (Just TryCabalProjectPath)]
    , testCase "an answer with a message from hdb, or without a reply, gets no hint" $ do
        let lib = "/work/lib/src/Lib.hs"
        answersFor [BreakpointStatus (breakpointAt lib 2) (NotVerified "no code")] @?= [NotVerified "no code"]
        answersFor [BreakpointStatus (breakpointAt lib 2) NoAnswer] @?= [NoAnswer]
    ]
  where
    verified file line = BreakpointStatus (breakpointAt file line) (Verified (Just line))
    unverified file line = BreakpointStatus (breakpointAt file line) (CannotStop Nothing)
    answersFor = map statusAnswer . withPathHints "/work/demo"
