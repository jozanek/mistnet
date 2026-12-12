module PathTests (pathTests) where

import Mistnet.Snapshot (breakpointPaths, outsideProject, pathThroughProject)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

pathTests :: TestTree
pathTests =
  testGroup
    "Breakpoint paths"
    [ testCase "a path that is relative or inside the project folder has no second form" $ do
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
    ]
