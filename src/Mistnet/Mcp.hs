{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The MCP server of mistnet, over stdio. The tool @snapshot@ calls the
-- same core and returns the same text as the CLI. The session tools
-- (@session_start@ and the others) keep a debug session open between calls.
module Mistnet.Mcp
  ( runMcpServer
  , mcpTools
  , handleTool
  ) where

import Control.Exception (finally)
import Data.Aeson.Text (encodeToLazyText)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Version (showVersion)
import MCP.Server
import MCP.Server.Derive
import Mistnet.Breakpoints (parseBreakpointSpec)
import Mistnet.Mcp.Tool
import Mistnet.Options
import Mistnet.Render (renderSessionReply, renderSnapshot)
import Mistnet.Run.Types
import Mistnet.Session
  ( Sessions
  , closeSessions
  , endSession
  , evaluateInSession
  , newSessions
  , setSessionBreakpoints
  , startSession
  , stepSession
  )
import Mistnet.Snapshot
import Paths_mistnet qualified

runMcpServer :: IO ()
runMcpServer = do
  sessions <- newSessions sessionIdleTime
  -- At the end of stdin the server returns. Then stop the hdb of an open
  -- session: other threads do not run their cleanup when the program ends.
  runMcpServerStdio
    McpServerInfo
      { serverName = "mistnet"
      , serverVersion = T.pack (showVersion Paths_mistnet.version)
      , serverInstructions =
          "Debug a Haskell program with hdb, the debugger for GHC: "
            <> "see the stack, the local variables and the values of expressions at a breakpoint or at an exception. "
            <> "Use the snapshot tool for one look: one call runs the program to its stops, and then the session ends. "
            <> "Use session_start when you expect more than one look: to try another breakpoint or condition, "
            <> "to evaluate more expressions at the same stop, or to step through the code. "
            <> "A session loads the project once, and each later call takes less than a second. "
            <> "A load of a large project can take 10 seconds or more."
      }
    noHandlers {tools = Just (mcpTools sessions)}
    `finally` closeSessions sessions

-- | A session ends after this many seconds without a call.
sessionIdleTime :: Int
sessionIdleTime = 600

-- | The handlers that list and call the tools.
mcpTools :: Sessions -> (ToolListHandler, ToolCallHandler)
mcpTools sessions = (listTools, explainArguments listTools callTool)
  where
    handle = handleTool sessions
    (listTools, callTool) = $(deriveToolHandlerWithDescription ''Tool 'handle toolDescriptions)

-- | Run one tool call. Wrong input gives the same message as the CLI.
handleTool :: Sessions -> ClientContext -> Tool -> IO Content
handleTool sessions _ tool =
  ContentText <$> case tool of
    Snapshot {project, entry, args, breakpoints, exceptions, expressions, stops, timeout} ->
      withRequest
        buildSnapshotRequest
        SnapshotOptions
          { snapshotRunOptions =
              toolOptions RunInput {project, entry, args, breakpoints, exceptions, expressions, timeout}
          , snapshotStops = stops
          }
        (fmap renderSnapshot . runSnapshot)
    SessionStart input ->
      withRequest
        buildRunRequest
        (toolOptions input)
        (fmap renderSessionReply . startSession sessions)
    SessionStep {action} -> renderSessionReply <$> stepSession sessions (toResume action)
    SessionEvaluate {expressions} -> case fromMaybe [] expressions of
      [] -> pure "mistnet: give at least one expression."
      given -> renderSessionReply <$> evaluateInSession sessions given
    SessionBreakpoints {breakpoints, expressions} ->
      case traverse parseBreakpointSpec (fromMaybe [] breakpoints) of
        Left problem -> pure ("mistnet: " <> problem)
        Right specs -> renderSessionReply <$> setSessionBreakpoints sessions specs expressions
    SessionEnd -> renderSessionReply <$> endSession sessions
  where
    withRequest build options run = build options >>= either (pure . ("mistnet: " <>)) run
    toResume Continue = ResumeContinue
    toResume Next = ResumeNext
    toResume StepIn = ResumeStepIn

-- | The options for the input of a run. 'Snapshot' adds its stop limit.
toolOptions :: RunInput -> RunOptions
toolOptions RunInput {project, entry, args, breakpoints, exceptions, expressions, timeout} =
  defaultRunOptions
    { optionsProject = T.unpack <$> project
    , optionsEntry = T.unpack <$> entry
    , optionsArgs = fromMaybe [] args
    , optionsBreakpoints = fromMaybe [] breakpoints
    , optionsExceptions = maybe NoExceptionStops toExceptionStops exceptions
    , optionsExpressions = fromMaybe [] expressions
    , optionsTimeout = timeout
    }
  where
    toExceptionStops None = NoExceptionStops
    toExceptionStops Uncaught = UncaughtExceptions
    toExceptionStops All = AllExceptions

-- | An argument of the wrong type, or a missing argument, gives a tool
-- error, not a protocol error (MCP 2025-11-25, "Error Handling"). The client
-- then shows the message to the agent, and the agent can correct the call.
-- The message says what the input schema of the tool expects.
explainArguments :: ToolListHandler -> ToolCallHandler -> ToolCallHandler
explainArguments listTools callTool context name arguments =
  callTool context name arguments >>= \case
    Left (InvalidParams problem) -> explain problem
    Left (MissingRequiredParams problem) -> explain problem
    result -> pure result
  where
    explain problem = do
      definitions <- listTools context
      let inputSchema = toolDefinitionInputSchema <$> find ((== name) . toolDefinitionName) definitions
      pure (Right (Complete (toolError ("mistnet: " <> argumentProblem inputSchema arguments problem))))

-- | The message for an argument that the library cannot read, or that is
-- missing. The message of the library starts with the name of the argument:
-- @field 'NAME'@. When the name or its type is not known, the message of
-- the library stays.
argumentProblem :: Maybe Schema -> Map Text Value -> Text -> Text
argumentProblem inputSchema arguments problem = fromMaybe problem $ do
  name <- T.takeWhile (/= '\'') <$> T.stripPrefix "field '" problem
  Schema _ (SchemaObject properties _) <- inputSchema
  Schema _ shape <- lookup name properties
  expected <- describeShape shape
  pure $ case Map.lookup name arguments of
    Just given ->
      "the argument " <> name <> " must be " <> expected <> ", not " <> TL.toStrict (encodeToLazyText given)
    Nothing -> "the argument " <> name <> " is missing. It must be " <> expected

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
