{-# LANGUAGE OverloadedStrings #-}

-- | The arguments of the MCP tools: their options, and arguments of the
-- wrong type. The tool reads its arguments before it starts hdb, so these
-- tests need no hdb.
module McpArgumentTests (mcpArgumentTests) where

import Data.Aeson (Value, object, toJSON, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import MCP.Server
import Mistnet.Mcp (mcpTools, toolOptions)
import Mistnet.Mcp.Tool (ExceptionChoice (..), RunInput (..))
import Mistnet.Options (RunOptions (..), defaultRunOptions)
import Mistnet.Run.Types (ExceptionStops (..))
import Mistnet.Session (newSessions)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

mcpArgumentTests :: TestTree
mcpArgumentTests =
  testGroup
    "MCP arguments"
    [ testCase "each field of the input goes to its own option" $
        toolOptions
          RunInput
            { project = Just "the project"
            , entry = Just "the entry"
            , args = Just ["an argument"]
            , breakpoints = Just ["a breakpoint"]
            , exceptions = Just Uncaught
            , expressions = Just ["an expression"]
            , timeout = Just 7
            }
          @?= defaultRunOptions
            { optionsProject = Just "the project"
            , optionsEntry = Just "the entry"
            , optionsArgs = ["an argument"]
            , optionsBreakpoints = ["a breakpoint"]
            , optionsExceptions = UncaughtExceptions
            , optionsExpressions = ["an expression"]
            , optionsTimeout = Just 7
            }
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
