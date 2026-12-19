{-# LANGUAGE OverloadedStrings #-}

-- | The core turns hdb's answers into mistnet's types.
module ConventionTests (conventionTests) where

import Mistnet.Dap.Message (EvaluateResult (..), Variable (..))
import Mistnet.Run.Types (Evaluation (..), Local (..), fromEvaluateResult, fromVariable)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

conventionTests :: TestTree
conventionTests =
  testGroup
    "hdb conventions"
    [ testCase "the type and the reference of an evaluate reply tell the cases apart" $ do
        fromEvaluateResult (EvaluateResult "6" (Just "Int") 0) @?= Typed "6" "Int"
        fromEvaluateResult (EvaluateResult "Prelude.read: no parse" (Just "SomeException") 0)
          @?= Threw "Prelude.read: no parse"
        fromEvaluateResult (EvaluateResult "Variable not in scope: y" (Just "") 0) @?= Untyped "Variable not in scope: y"
        -- hdb 0.15.0.0 always sends a type, but DAP does not require one.
        fromEvaluateResult (EvaluateResult "" Nothing 0) @?= Untyped ""
    , testCase "a value of type SomeException is a value, not a thrown exception" $
        fromEvaluateResult (EvaluateResult "user error (x)" (Just "SomeException") 7)
          @?= Typed "user error (x)" "SomeException"
    , testCase "a lazy variable has no value" $ do
        fromVariable (Variable "report" (Just "Report") "_" True) @?= Local "report" (Just "Report") Nothing
        fromVariable (Variable "n" (Just "Int") "6" False) @?= Local "n" (Just "Int") (Just "6")
        -- Only the lazy mark counts. An evaluated value can show as _, for
        -- example a SomeException whose text is _.
        fromVariable (Variable "e" (Just "SomeException") "_" False) @?= Local "e" (Just "SomeException") (Just "_")
    ]
