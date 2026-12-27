{-# LANGUAGE OverloadedStrings #-}

-- | The arguments of the MCP tools: the request that they give, and
-- arguments of the wrong type. The tool reads its arguments before it starts
-- hdb, so these tests need no hdb.
module McpArgumentTests (mcpArgumentTests) where

import Control.Exception (finally)
import Data.Aeson (Value (Null, String), object, toJSON, (.=))
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import MCP.Server
import Mistnet.Mcp (mcpTools)
import Mistnet.Run (Connector)
import Mistnet.Run.Types (ExceptionStops (..), Failure (..), RunRequest (..), breakpointAt, defaultRequest)
import Mistnet.Session (closeSessions, newSessions, newSessionsWith)
import ScriptedPeer (Action (..), on, peerConnector, peerReport, withPeer)
import ScriptedTests (atFirstStop, disconnected, int, stopSteps, stopped, withProject)
import System.Directory (canonicalizePath)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

mcpArgumentTests :: TestTree
mcpArgumentTests =
  testGroup
    "MCP arguments"
    [ testCase "each argument of session_start goes to its own field of the request" $
        withSystemTempDirectory "mistnet-arguments" $ \tmp -> do
          root <- canonicalizePath tmp
          writeFile (root </> "Entry.hs") ""
          seen <- newIORef Nothing
          let recorder :: Connector
              recorder request action = writeIORef seen (Just request) >> action (Left (NoHdb Nothing))
          sessions <- newSessionsWith recorder 600
          _ <-
            snd (mcpTools sessions) anonymousContext "session_start" $
              Map.fromList
                [ ("project", toJSON root)
                , ("entry", toJSON ("Entry.hs" :: Text))
                , ("args", toJSON ["an argument" :: Text])
                , ("breakpoints", toJSON ["A.hs:5" :: Text])
                , ("exceptions", toJSON ("uncaught" :: Text))
                , ("expressions", toJSON ["an expression" :: Text])
                , ("timeout", toJSON (7 :: Int))
                ]
          request <- readIORef seen
          request
            @?= Just
              (defaultRequest root "Entry.hs")
                { requestArgs = ["an argument"]
                , requestBreakpoints = [breakpointAt "A.hs" 5]
                , requestExceptionStops = UncaughtExceptions
                , requestExpressions = ["an expression"]
                , requestStopTimeout = 7
                }
    , testCase "each argument of session_breakpoints goes to its own field" $
        withProject $ \root -> do
          let script =
                atFirstStop root
                  ++ [ on
                         "setBreakpoints"
                         [Respond (object ["breakpoints" .= [object ["verified" .= True, "line" .= int 9]]])]
                     , on "continue" [Respond Null, stopped]
                     ]
                  ++ stopSteps root
                  ++ [ on
                         "evaluate"
                         [Respond (object ["result" .= String "42", "type" .= String "Int", "variablesReference" .= int 0])]
                     , disconnected
                     ]
          withPeer script $ \peer -> do
            sessions <- newSessionsWith (peerConnector peer) 600
            let runTool name arguments = snd (mcpTools sessions) anonymousContext name (Map.fromList arguments)
            flip finally (closeSessions sessions) $ do
              _ <- runTool "session_start" [("project", toJSON root)]
              set <-
                runTool
                  "session_breakpoints"
                  [ ("breakpoints", toJSON ["app/Main.hs:9" :: Text])
                  , ("expressions", toJSON ["new expression" :: Text])
                  ]
              case set of
                Right (Complete ToolResult {toolResultContent = [ContentText text]}) ->
                  assertBool (T.unpack text) ("app/Main.hs:9  verified" `T.isInfixOf` text)
                other -> assertFailure ("expected breakpoints text, got " ++ show other)
              moved <- runTool "session_step" [("action", toJSON ("continue" :: Text))]
              case moved of
                Right (Complete ToolResult {toolResultContent = [ContentText text]}) ->
                  assertBool (T.unpack text) ("new expression :: Int = 42" `T.isInfixOf` text)
                other -> assertFailure ("expected stop text, got " ++ show other)
              _ <- runTool "session_end" []
              pure ()
            peerReport peer >>= (@?= [])
    , testCase "the stop limit of a snapshot reaches its check" $
        withSystemTempDirectory "mistnet-arguments" $ \root -> do
          writeFile (root </> "Main.hs") ""
          result <- call [("project", toJSON root), ("stops", toJSON (0 :: Int))]
          case result of
            Right (Complete ToolResult {toolResultContent = [ContentText text]}) ->
              text @?= "mistnet: the number of stops must be 1 or more"
            other -> assertFailure ("expected a text, got " ++ show other)
    , testCase "an array for an integer" $
        call [("stops", toJSON [1 :: Int])]
          >>= expectToolError "mistnet: the argument stops must be an integer, not [1]"
    , testCase "the text of a JSON array for a choice" $
        call [("exceptions", toJSON ("[\"uncaught\"]" :: Text))]
          >>= expectToolError
            "mistnet: the argument exceptions must be the string none, uncaught or all, not \"[\\\"uncaught\\\"]\""
    , testCase "a choice with quote characters inside" $
        call [("exceptions", toJSON ("\"uncaught\"" :: Text))]
          >>= expectToolError
            "mistnet: the argument exceptions must be the string none, uncaught or all, not \"\\\"uncaught\\\"\""
    , testCase "a string for an array" $
        call [("breakpoints", toJSON ("app/Main.hs:5" :: Text))]
          >>= expectToolError "mistnet: the argument breakpoints must be an array of strings, not \"app/Main.hs:5\""
    , testCase "an action that is not a choice" $
        callTool "session_step" [("action", toJSON ("step_out" :: Text))]
          >>= expectToolError "mistnet: the argument action must be the string continue, next or step_in, not \"step_out\""
    , testCase "a required argument that is missing" $
        callTool "session_step" []
          >>= expectToolError "mistnet: the argument action is missing. It must be the string continue, next or step_in"
    , testCase "every argument of every input schema has a message" $ do
        arguments <- toolArguments
        assertBool "the input schemas have no arguments" (not (null arguments))
        mapM_ (uncurry checkArgument) arguments
    , testCase "an unknown tool stays a protocol error" $ do
        result <- callTool "nosuch" []
        case result of
          Left (UnknownTool _) -> pure ()
          other -> assertFailure ("expected UnknownTool, got " ++ show other)
    ]

call :: [(Text, Value)] -> IO (Either Error (Outcome ToolResult))
call = callTool "snapshot"

callTool :: Text -> [(Text, Value)] -> IO (Either Error (Outcome ToolResult))
callTool name arguments = do
  sessions <- newSessions 600
  snd (mcpTools sessions) anonymousContext name (Map.fromList arguments)

expectToolError :: Text -> Either Error (Outcome ToolResult) -> IO ()
expectToolError message result = result @?= Right (Complete (toolError message))

-- | Each tool with each argument of its published input schema.
toolArguments :: IO [(Text, Text)]
toolArguments = do
  sessions <- newSessions 600
  definitions <- fst (mcpTools sessions) anonymousContext
  pure
    [ (toolDefinitionName definition, name)
    | definition@ToolDefinition {toolDefinitionInputSchema = Schema _ (SchemaObject properties _)} <- definitions
    , (name, _) <- properties
    ]

-- | An object is wrong for every argument of the tools.
checkArgument :: Text -> Text -> IO ()
checkArgument tool name = do
  result <- callTool tool [(name, object ["x" .= (1 :: Int)])]
  case result of
    Right (Complete ToolResult {toolResultIsError = True, toolResultContent = [ContentText text]}) ->
      assertBool (T.unpack text) (("mistnet: the argument " <> name <> " must be ") `T.isPrefixOf` text)
    other ->
      assertFailure ("expected a tool error for " ++ T.unpack name ++ " of " ++ T.unpack tool ++ ", got " ++ show other)
