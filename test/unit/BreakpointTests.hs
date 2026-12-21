{-# LANGUAGE OverloadedStrings #-}

-- | The syntax of breakpoints. The setting, with the paths and the hints, is
-- in "ScriptedTests".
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
    ]
