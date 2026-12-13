{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The MCP server of mistnet: one tool, @snapshot@, over stdio. It calls
-- the same core and returns the same text as the CLI.
module Mistnet.Mcp
  ( runMcpServer
  , snapshotTool
  , handleTool
  ) where

import Data.Aeson.Text (encodeToLazyText)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import MCP.Server
import MCP.Server.Derive
import Mistnet.Mcp.Tool
import Mistnet.Options
import Mistnet.Render (renderSnapshot)
import Mistnet.Snapshot

runMcpServer :: IO ()
runMcpServer =
  runMcpServerStdio
    McpServerInfo
      { serverName = "mistnet"
      , serverVersion = "0.1.0.0"
      , serverInstructions =
          "Use the snapshot tool to run a Haskell program under hdb, the debugger for GHC, "
            <> "and to see the stack, the local variables and the values of expressions."
      }
    noHandlers {tools = Just snapshotTool}

-- | The handlers that list and call the tool.
snapshotTool :: (ToolListHandler, ToolCallHandler)
snapshotTool = (listTools, explainArguments listTools callTool)
  where
    (listTools, callTool) = $(deriveToolHandlerWithDescription ''Tool 'handleTool toolDescriptions)

-- | Run one snapshot. Wrong input gives the same message as the CLI.
handleTool :: ClientContext -> Tool -> IO Content
handleTool _ tool = do
  built <- buildRequest (toolOptions tool)
  case built of
    Left problem -> pure (ContentText ("mistnet: " <> problem))
    Right req -> ContentText . renderSnapshot <$> runSnapshot req

toolOptions :: Tool -> Options
toolOptions tool =
  defaultOptions
    { optionsProject = T.unpack <$> project tool
    , optionsEntry = T.unpack <$> entry tool
    , optionsArgs = fromMaybe [] (args tool)
    , optionsBreakpoints = fromMaybe [] (breakpoints tool)
    , optionsExceptions = maybe NoExceptionStops toExceptionStops (exceptions tool)
    , optionsExpressions = fromMaybe [] (expressions tool)
    , optionsStops = stops tool
    , optionsTimeout = timeout tool
    }
  where
    toExceptionStops None = NoExceptionStops
    toExceptionStops Uncaught = UncaughtExceptions
    toExceptionStops All = AllExceptions

-- | An argument of the wrong type gives a tool error, not a protocol error
-- (MCP 2025-11-25, "Error Handling"). The client then shows the message to
-- the agent, and the agent can correct the call. The message says what the
-- input schema of the tool expects.
explainArguments :: ToolListHandler -> ToolCallHandler -> ToolCallHandler
explainArguments listTools callTool context name arguments =
  callTool context name arguments >>= \case
    Left (InvalidParams problem) -> do
      definitions <- listTools context
      let inputSchema = toolDefinitionInputSchema <$> find ((== name) . toolDefinitionName) definitions
      pure (Right (Complete (toolError ("mistnet: " <> argumentProblem inputSchema arguments problem))))
    result -> pure result

-- | The message for an argument that the library cannot read. The message
-- of the library starts with the name of the argument: @field 'NAME': @.
-- When the name or its type is not known, the message of the library stays.
argumentProblem :: Maybe Schema -> Map Text Value -> Text -> Text
argumentProblem inputSchema arguments problem = fromMaybe problem $ do
  name <- T.takeWhile (/= '\'') <$> T.stripPrefix "field '" problem
  Schema _ (SchemaObject properties _) <- inputSchema
  Schema _ shape <- lookup name properties
  expected <- describeShape shape
  given <- Map.lookup name arguments
  pure ("the argument " <> name <> " must be " <> expected <> ", not " <> TL.toStrict (encodeToLazyText given))

describeShape :: SchemaType -> Maybe Text
describeShape = \case
  SchemaString Nothing -> Just "a string"
  SchemaString (Just choices) -> Just ("the string " <> orList choices)
  SchemaInteger -> Just "an integer"
  SchemaNumber -> Just "a number"
  SchemaBoolean -> Just "true or false"
  SchemaArray (Schema _ item) -> ("an array of " <>) <$> describeItems item
  _ -> Nothing
  where
    describeItems = \case
      SchemaString Nothing -> Just "strings"
      SchemaInteger -> Just "integers"
      SchemaNumber -> Just "numbers"
      _ -> Nothing

orList :: [Text] -> Text
orList choices = case reverse choices of
  [] -> ""
  [one] -> one
  lastOne : others -> T.intercalate ", " (reverse others) <> " or " <> lastOne
