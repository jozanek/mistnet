{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Decode real messages from hdb 0.15.0.0. The samples come from DAP
-- traces of hdb sessions, with other names and line numbers.
module MessageTests (messageTests) where

import Data.Aeson (Value (..), eitherDecodeStrict, object, (.=))
import Data.ByteString (ByteString)
import Mistnet.Dap.Message
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

messageTests :: TestTree
messageTests =
  testGroup
    "Message"
    [ testCase "stopped event"
        $ incoming
          "{\"seq\":20,\"type\":\"event\",\"event\":\"stopped\",\"body\":{\"allThreadsStopped\":false,\"hitBreakpointIds\":[0],\"preserveFocusHint\":false,\"reason\":\"breakpoint\",\"threadId\":8}}"
        $ \case
          IncomingEvent (Event "stopped" b) ->
            fromBody b @?= Right (StoppedBody "breakpoint" (Just 8) Nothing)
          other -> unexpected other
    , testCase "output event without a category"
        $ incoming
          "{\"seq\":5,\"type\":\"event\",\"event\":\"output\",\"body\":{\"output\":\"Session setup with hie-bios was successful.\\n\"}}"
        $ \case
          IncomingEvent (Event "output" b) ->
            fromBody b @?= Right (OutputBody Nothing "Session setup with hie-bios was successful.\n")
          other -> unexpected other
    , testCase "failed response"
        $ incoming
          "{\"seq\":9,\"type\":\"response\",\"request_seq\":7,\"command\":\"variables\",\"success\":false,\"message\":\"Aborted debugger thread\"}"
        $ \case
          IncomingResponse r -> do
            responseRequestSeq r @?= 7
            responseSuccess r @?= False
            responseMessage r @?= Just "Aborted debugger thread"
            responseBody r @?= Null
          other -> unexpected other
    , testCase "reverse request" $
        incoming "{\"seq\":3,\"type\":\"request\",\"command\":\"runInTerminal\",\"arguments\":{}}" $ \case
          IncomingRequest 3 "runInTerminal" -> pure ()
          other -> unexpected other
    , testCase "setBreakpoints body"
        $ body
          "{\"breakpoints\":[{\"column\":5,\"endColumn\":30,\"endLine\":12,\"id\":0,\"line\":12,\"source\":{\"path\":\"/p/src/Report.hs\"},\"verified\":true}]}"
        $ \b -> fieldOf "breakpoints" b @?= Right [BreakpointResult True (Just 12) Nothing]
    , testCase "breakpointLocations body" $ do
        body
          "{\"breakpoints\":[{\"column\":15,\"endColumn\":20,\"endLine\":12,\"line\":12}]}"
          $ \b -> fieldOf "breakpoints" b @?= Right [BreakpointLocation 12]
        body "{\"breakpoints\":[]}" $ \b -> fieldOf "breakpoints" b @?= Right ([] :: [BreakpointLocation])
    , testCase "stackTrace body"
        $ body
          "{\"stackFrames\":[{\"column\":5,\"endColumn\":30,\"endLine\":12,\"id\":1,\"line\":12,\"name\":\"Report.loadReport\",\"source\":{\"path\":\"/p/src/Report.hs\"}}],\"totalFrames\":1}"
        $ \b ->
          fieldOf "stackFrames" b
            @?= Right [StackFrame 1 "Report.loadReport" (Just "/p/src/Report.hs") 12 5]
    , testCase "scopes body"
        $ body
          "{\"scopes\":[{\"expensive\":false,\"name\":\"Locals\",\"presentationHint\":\"locals\",\"variablesReference\":2},{\"expensive\":true,\"name\":\"Module\",\"variablesReference\":3}]}"
        $ \b -> fieldOf "scopes" b @?= Right [Scope "Locals" 2 False, Scope "Module" 3 True]
    , testCase "variables body"
        $ body
          "{\"variables\":[{\"evaluateName\":\"_result\",\"name\":\"_result\",\"presentationHint\":{\"lazy\":false},\"type\":\"IO Report\",\"value\":\"<fn> :: IO Report\",\"variablesReference\":0},{\"evaluateName\":\"report\",\"name\":\"report\",\"presentationHint\":{\"lazy\":true},\"type\":\"Report\",\"value\":\"_\",\"variablesReference\":5}]}"
        $ \b ->
          fieldOf "variables" b
            @?= Right
              [ Variable "_result" (Just "IO Report") "<fn> :: IO Report" False
              , Variable "report" (Just "Report") "_" True
              ]
    , testCase "evaluate body" $
        body "{\"result\":\"Prelude.read: no parse\",\"type\":\"SomeException\",\"variablesReference\":0}" $ \b ->
          fromBody b @?= Right (EvaluateResult "Prelude.read: no parse" (Just "SomeException") 0)
    , testCase "an evaluate body without variablesReference is an error" $
        body "{\"result\":\"6\",\"type\":\"Int\"}" $ \b ->
          case fromBody b :: Either String EvaluateResult of
            Left _ -> pure ()
            Right result -> assertFailure ("decoded: " ++ show result)
    , testCase "exceptionInfo body"
        $ body
          "{\"exceptionId\":\"ErrorCall\",\"description\":\"Prelude.head: empty list\",\"breakMode\":\"always\",\"details\":{\"typeName\":\"ErrorCall\",\"stackTrace\":\"HasCallStack backtrace:\\n  head, called at src/Report.hs:20:9\"}}"
        $ \b ->
          fromBody b
            @?= Right
              ( ExceptionInfo
                  "ErrorCall"
                  (Just "Prelude.head: empty list")
                  (Just "HasCallStack backtrace:\n  head, called at src/Report.hs:20:9")
              )
    , testCase "a request without arguments has no arguments field" $
        requestMessage 4 "configurationDone" Null
          @?= object ["seq" .= (4 :: Int), "type" .= ("request" :: String), "command" .= ("configurationDone" :: String)]
    ]

incoming :: ByteString -> (Incoming -> Assertion) -> Assertion
incoming bytes check =
  case eitherDecodeStrict bytes >>= decodeIncoming of
    Right msg -> check msg
    Left err -> assertFailure err

body :: ByteString -> (Value -> Assertion) -> Assertion
body bytes check =
  case eitherDecodeStrict bytes of
    Right value -> check value
    Left err -> assertFailure err

unexpected :: Incoming -> Assertion
unexpected msg = assertFailure ("unexpected message: " ++ show msg)
