{-# LANGUAGE OverloadedStrings #-}

-- | The core turns hdb's answers at a stop into mistnet's types. The peer
-- sends the answers.
module ConventionTests (conventionTests) where

import Data.Aeson (Value (String), object, (.=))
import Data.Text (Text)
import Mistnet.Run.Types
import Mistnet.Snapshot
import ScriptedPeer
import ScriptedTests
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

conventionTests :: TestTree
conventionTests =
  testGroup
    "hdb conventions"
    [ testCase "the type and the reference of an evaluate reply tell the cases apart" $ do
        evaluationOf ["result" .= String "6", "type" .= String "Int", "variablesReference" .= int 0]
          >>= (@?= Typed "6" "Int")
        evaluationOf ["result" .= String "Prelude.read: no parse", "type" .= String "SomeException", "variablesReference" .= int 0]
          >>= (@?= Threw "Prelude.read: no parse")
        evaluationOf ["result" .= String "Variable not in scope: y", "type" .= String "", "variablesReference" .= int 0]
          >>= (@?= Untyped "Variable not in scope: y")
        -- hdb 0.15.0.0 always sends a type, but DAP does not require one.
        evaluationOf ["result" .= String "", "variablesReference" .= int 0]
          >>= (@?= Untyped "")
    , testCase "a value of type SomeException is a value, not a thrown exception" $
        evaluationOf ["result" .= String "user error (x)", "type" .= String "SomeException", "variablesReference" .= int 7]
          >>= (@?= Typed "user error (x)" "SomeException")
    , testCase "a lazy variable has no value" $ do
        let variable name kind value lazy =
              object
                [ "name" .= String name
                , "type" .= String kind
                , "value" .= String value
                , "presentationHint" .= object ["lazy" .= lazy]
                ]
        locals <-
          localsFrom
            [ variable "report" "Report" "_" True
            , variable "n" "Int" "6" False
            , -- Only the lazy mark counts. An evaluated value can show as _, for
              -- example a SomeException whose text is _.
              variable "e" "SomeException" "_" False
            ]
        locals
          @?= [ Local "report" (Just "Report") Nothing
              , Local "n" (Just "Int") (Just "6")
              , Local "e" (Just "SomeException") (Just "_")
              ]
    ]
  where
    evaluationOf reply = do
      stop <- stopWith (\root -> atFirstStop root ++ [on "evaluate" [Respond (object reply)]]) ["x"]
      case stopValues stop of
        [("x", evaluation)] -> pure evaluation
        other -> assertFailure ("expected one value, got " ++ show other)
    localsFrom variables =
      stopLocals
        <$> stopWith
          (\root -> init (atFirstStop root) ++ [on "variables" [Respond (object ["variables" .= variables])]])
          []

-- | The first stop of a snapshot with these expressions. The script goes up
-- to the last request at the stop.
stopWith :: (FilePath -> Script) -> [Text] -> IO Stop
stopWith script expressions =
  withProject $ \root -> do
    scripted <- runScripted root (\r -> r {requestExpressions = expressions}) 1 (script root ++ [disconnected])
    scriptedReport scripted @?= []
    case resultStops (scriptedResult scripted) of
      [stop] -> pure stop
      other -> assertFailure ("expected one stop, got " ++ show other)
