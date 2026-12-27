{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Talk to @mistnet mcp@ over stdio, as an MCP client does. mistnet runs
-- as a child process (see "MistnetProcess").
module McpTests
  ( mcpTests
  , Server (..)
  , handshake
  , send
  , callTool
  , toolCall
  ) where

import Control.Exception (bracket)
import Control.Monad (void)
import Data.Aeson (Object, Value, decodeStrict, encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (Pair, Parser, parseMaybe)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.List (stripPrefix)
import Data.Text (Text)
import Data.Text qualified as T
import MistnetProcess (mistnetProcess)
import System.Directory (makeAbsolute)
import System.IO (Handle, IOMode (WriteMode), hFlush, openFile)
import System.Process
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

mcpTests :: TestTree
mcpTests =
  testGroup
    "MCP"
    [ testCase "the server gives its name and the version from mistnet.cabal" $ do
        version <- cabalVersion
        withServerReply $ \_ reply -> do
          info <- expectJust ("the serverInfo in " ++ show reply) (parseMaybe serverInfo reply)
          info @?= ("mistnet", T.pack version)
    , testCase "the server lists the snapshot tool and the session tools" $
        withServer $ \server -> do
          reply <- call server 2 "tools/list" (object [])
          names <- expectJust "tool names" (parseMaybe toolNames reply)
          names
            @?= ["snapshot", "session_start", "session_step", "session_evaluate", "session_breakpoints", "session_end"]
    , testCase "the snapshot tool returns the same text as the core" $ do
        root <- makeAbsolute "test/integration/programs/counter"
        withServer $ \server -> do
          text <-
            callTool
              server
              2
              "snapshot"
              [ "project" .= root
              , "breakpoints" .= (["app/Main.hs:17"] :: [Text])
              , "expressions" .= (["itemName item", "doubled"] :: [Text])
              ]
          expected <- readFile "test/integration/golden/counter-breakpoint.txt"
          T.unpack text @?= expected
    , testCase "wrong input gives the same message as the CLI" $ do
        root <- makeAbsolute "test/integration/programs/counter"
        withServer $ \server -> do
          text <- callTool server 2 "snapshot" ["project" .= root, "breakpoints" .= (["app/Main.hs"] :: [Text])]
          assertBool (T.unpack text) ("mistnet: cannot read the breakpoint" `T.isPrefixOf` text)
    , testCase "an argument of the wrong type gives a tool error" $
        withServer $ \server -> do
          reply <- call server 2 "tools/call" (toolParams "snapshot" ["stops" .= [1 :: Int]])
          text <- expectJust ("the text in " ++ show reply) (parseMaybe contentText reply)
          text @?= "mistnet: the argument stops must be an integer, not [1]"
          parseMaybe isError reply @?= Just True
    ]

data Server = Server Handle Handle

-- | Start the server, and do the MCP handshake.
withServer :: (Server -> IO a) -> IO a
withServer action = withServerReply (\server _ -> action server)

withServerReply :: (Server -> Value -> IO a) -> IO a
withServerReply action = do
  devNull <- openFile "/dev/null" WriteMode
  mcpProcess <- mistnetProcess ["mcp"]
  bracket
    (createProcess mcpProcess {std_in = CreatePipe, std_out = CreatePipe, std_err = UseHandle devNull})
    (\(_, _, _, process) -> terminateProcess process >> void (waitForProcess process))
    $ \case
      (Just input, Just output, _, _) -> do
        let server = Server input output
        reply <- handshakeReply server
        action server reply
      _ -> assertFailure "cannot start mistnet mcp"

-- | The MCP handshake: the initialize request, then the initialized
-- notification.
handshake :: Server -> IO ()
handshake = void . handshakeReply

handshakeReply :: Server -> IO Value
handshakeReply server = do
  reply <-
    call server 1 "initialize" $
      object
        [ "protocolVersion" .= ("2025-06-18" :: Text)
        , "capabilities" .= object []
        , "clientInfo" .= object ["name" .= ("mistnet-test" :: Text), "version" .= ("0" :: Text)]
        ]
  send server (object ["jsonrpc" .= ("2.0" :: Text), "method" .= ("notifications/initialized" :: Text)])
  pure reply

-- | Send a request, and wait for the reply with the same id.
call :: Server -> Int -> Text -> Value -> IO Value
call server requestId method params = do
  send server (object ["jsonrpc" .= ("2.0" :: Text), "id" .= requestId, "method" .= method, "params" .= params])
  receive
  where
    Server _ output = server
    receive = do
      line <- timeout 120000000 (BC.hGetLine output)
      case line of
        Nothing -> assertFailure ("no reply to " ++ T.unpack method ++ " within 120 s")
        Just bytes -> case decodeStrict bytes of
          Just reply | parseMaybe (withObject "reply" (.: "id")) reply == Just requestId -> pure reply
          _ -> receive

send :: Server -> Value -> IO ()
send (Server input _) message = do
  BL.hPut input (encode message <> "\n")
  hFlush input

-- | Call a tool, and return the text of its answer.
callTool :: Server -> Int -> Text -> [Pair] -> IO Text
callTool server requestId name arguments = do
  reply <- call server requestId "tools/call" (toolParams name arguments)
  expectJust ("the text in " ++ show reply) (parseMaybe contentText reply)

-- | The request for a tool call, to send it without a wait for the answer.
toolCall :: Int -> Text -> [Pair] -> Value
toolCall requestId name arguments =
  object
    [ "jsonrpc" .= ("2.0" :: Text)
    , "id" .= requestId
    , "method" .= ("tools/call" :: Text)
    , "params" .= toolParams name arguments
    ]

toolParams :: Text -> [Pair] -> Value
toolParams name arguments = object ["name" .= name, "arguments" .= object arguments]

serverInfo :: Value -> Parser (Text, Text)
serverInfo = withObject "reply" $ \o -> do
  result <- o .: "result"
  info <- result .: "serverInfo"
  (,) <$> info .: "name" <*> info .: "version"

toolNames :: Value -> Parser [Text]
toolNames = withObject "reply" $ \o -> do
  result <- o .: "result"
  tools <- result .: "tools"
  traverse (.: "name") (tools :: [Object])

contentText :: Value -> Parser Text
contentText = withObject "reply" $ \o -> do
  result <- o .: "result"
  content <- result .: "content"
  case content :: [Object] of
    first : _ -> first .: "text"
    [] -> fail "no content"

isError :: Value -> Parser Bool
isError = withObject "reply" $ \o -> do
  result <- o .: "result"
  result .: "isError"

expectJust :: String -> Maybe a -> IO a
expectJust what = maybe (assertFailure ("cannot read " ++ what)) pure

-- | The version in @mistnet.cabal@.
cabalVersion :: IO String
cabalVersion = do
  cabalFile <- readFile "mistnet.cabal"
  case [dropWhile (== ' ') rest | line <- lines cabalFile, Just rest <- [stripPrefix "version:" line]] of
    [version] | not (null version) -> pure version
    other -> assertFailure ("expected one version line in mistnet.cabal, got " ++ show other)
