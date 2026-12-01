{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The MCP server of mistnet: one tool, @snapshot@, over stdio. It calls
-- the same core and returns the same text as the CLI.
module Mistnet.Mcp
  ( runMcpServer
  , handleTool
  ) where

import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import MCP.Server
import MCP.Server.Derive
import Mistnet.Mcp.Tool
import Mistnet.Options
import Mistnet.Render (renderSnapshot)
import Mistnet.Snapshot

runMcpServer :: IO ()
runMcpServer = do
  let tools = $(deriveToolHandlerWithDescription ''Tool 'handleTool toolDescriptions)
  runMcpServerStdio
    McpServerInfo
      { serverName = "mistnet"
      , serverVersion = "0.1.0.0"
      , serverInstructions =
          "Use the snapshot tool to run a Haskell program under hdb, the debugger for GHC, "
            <> "and to see the stack, the local variables and the values of expressions."
      }
    noHandlers {tools = Just tools}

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
