{-# LANGUAGE OverloadedStrings #-}

-- | Arguments of the wrong type. The tool reads its arguments before it
-- starts hdb, so these tests need no hdb.
module McpArgumentTests (mcpArgumentTests) where

import Data.Aeson (Value, object, toJSON, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import MCP.Server
import Mistnet.Mcp (snapshotTool)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

mcpArgumentTests :: TestTree
mcpArgumentTests =
  testGroup
    "MCP arguments"
    [ testCase "an array for an integer" $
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
    , testCase "every argument of the input schema has a message" $ do
        names <- argumentNames
        assertBool "the input schema has no arguments" (not (null names))
        mapM_ checkArgument names
    , testCase "an unknown tool stays a protocol error" $ do
        result <- snd snapshotTool anonymousContext "nosuch" Map.empty
        case result of
          Left (UnknownTool _) -> pure ()
          other -> assertFailure ("expected UnknownTool, got " ++ show other)
    ]

call :: [(Text, Value)] -> IO (Either Error (Outcome ToolResult))
call arguments = snd snapshotTool anonymousContext "snapshot" (Map.fromList arguments)

expectToolError :: Text -> Either Error (Outcome ToolResult) -> IO ()
expectToolError message result = result @?= Right (Complete (toolError message))

-- | The names of the arguments in the published input schema.
argumentNames :: IO [Text]
argumentNames = do
  definitions <- fst snapshotTool anonymousContext
  pure
    [ name
    | ToolDefinition {toolDefinitionInputSchema = Schema _ (SchemaObject properties _)} <- definitions
    , (name, _) <- properties
    ]

-- | An object is wrong for every argument of the tool.
checkArgument :: Text -> IO ()
checkArgument name = do
  result <- call [(name, object ["x" .= (1 :: Int)])]
  case result of
    Right (Complete ToolResult {toolResultIsError = True, toolResultContent = [ContentText text]}) ->
      assertBool (T.unpack text) (("mistnet: the argument " <> name <> " must be ") `T.isPrefixOf` text)
    other -> assertFailure ("expected a tool error for " ++ T.unpack name ++ ", got " ++ show other)
