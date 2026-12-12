module PathTests (pathTests) where

import Mistnet.Snapshot (breakpointPath)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

pathTests :: TestTree
pathTests =
  testGroup
    "Breakpoint paths"
    [ testCase "a path relative to the project folder" $
        breakpointPath "/w/proj" "src/A.hs" @?= "/w/proj/src/A.hs"
    , testCase "a path with .. stays as it is" $
        breakpointPath "/w/proj" "../lib/src/Lib.hs" @?= "/w/proj/../lib/src/Lib.hs"
    , testCase "an absolute path inside the project folder stays as it is" $
        breakpointPath "/w/proj" "/w/proj/src/A.hs" @?= "/w/proj/src/A.hs"
    , testCase "an absolute path next to the project folder gets .." $
        breakpointPath "/w/proj" "/w/lib/src/Lib.hs" @?= "/w/proj/../lib/src/Lib.hs"
    , testCase "an absolute path further away gets more .." $
        breakpointPath "/w/a/proj" "/w/other/lib/Lib.hs" @?= "/w/a/proj/../../other/lib/Lib.hs"
    , testCase "a folder with the same start is not inside the project folder" $
        breakpointPath "/w/proj" "/w/project2/A.hs" @?= "/w/proj/../project2/A.hs"
    ]
