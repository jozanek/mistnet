{-# LANGUAGE OverloadedStrings #-}

module FramingTests (framingTests) where

import Data.Aeson (Value, decodeStrict, object, (.=))
import Mistnet.Dap.Framing (encodeFrame, splitFrame)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

framingTests :: TestTree
framingTests =
  testGroup
    "Framing"
    [ testCase "a frame splits back into its body" $ do
        let value = object ["seq" .= (1 :: Int), "type" .= ("request" :: String)]
        case splitFrame (encodeFrame value) of
          Right (Just (body, rest)) -> do
            (decodeStrict body :: Maybe Value) @?= Just value
            rest @?= ""
          other -> assertFailure ("unexpected result: " ++ show other)
    , testCase "an incomplete header needs more input" $
        splitFrame "Content-Length: 10\r\n" @?= Right Nothing
    , testCase "an incomplete body needs more input" $
        splitFrame "Content-Length: 10\r\n\r\n{\"a\":" @?= Right Nothing
    , testCase "two frames in one buffer" $ do
        let buffer = encodeFrame (object ["a" .= (1 :: Int)]) <> encodeFrame (object ["b" .= (2 :: Int)])
        case splitFrame buffer of
          Right (Just (body, rest)) -> do
            body @?= "{\"a\":1}"
            splitFrame rest @?= Right (Just ("{\"b\":2}", ""))
          other -> assertFailure ("unexpected result: " ++ show other)
    , testCase "the header name is case-insensitive, and other headers are ignored" $
        splitFrame "content-length: 2\r\nContent-Type: application/json\r\n\r\n{}"
          @?= Right (Just ("{}", ""))
    , testCase "a header without Content-Length is an error" $
        case splitFrame "Content-Type: x\r\n\r\n{}" of
          Left _ -> pure ()
          other -> assertFailure ("expected an error, got " ++ show other)
    ]
