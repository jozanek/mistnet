{-# LANGUAGE OverloadedStrings #-}

-- | The command line of mistnet.
module Mistnet.Cli
  ( main
  , Command (..)
  , commandInfo
  ) where

import Control.Exception (catch)
import Data.Text.IO qualified as TIO
import Mistnet.Mcp (runMcpServer)
import Mistnet.Options
import Mistnet.Render (renderSnapshot)
import Mistnet.ScriptSnapshot (runScriptSnapshot)
import Mistnet.Signals (Terminated (..), installSignalHandlers)
import Mistnet.Snapshot
import Options.Applicative
import System.Exit (ExitCode (..), exitWith)
import System.IO (hSetEncoding, stderr, stdout, utf8)

data Command
  = SnapshotCommand Options
  | McpCommand
  deriving (Eq, Show)

-- | Exit codes: 0 when the snapshot ran, 1 when mistnet could not run the
-- program, 2 for wrong input, 143 after SIGTERM. After SIGINT, GHC ends the
-- program with SIGINT. On both signals, mistnet stops hdb first.
main :: IO ()
main = do
  installSignalHandlers
  -- GHC's messages contain characters outside ASCII.
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  run `catch` \Terminated -> do
    TIO.hPutStrLn stderr "mistnet: stopped by SIGTERM"
    exitWith (ExitFailure 143)
  where
    run = do
      parsed <- execParser commandInfo
      case parsed of
        SnapshotCommand options -> runSnapshotCommand options
        McpCommand -> runMcpServer

runSnapshotCommand :: Options -> IO ()
runSnapshotCommand options = do
  built <- buildRequest options
  case built of
    Left problem -> do
      TIO.hPutStrLn stderr ("mistnet: " <> problem)
      exitWith (ExitFailure 2)
    Right req -> do
      result <- case optionsBackend options of
        DapBackend -> runSnapshot req
        ScriptBackend -> runScriptSnapshot req
      TIO.putStr (renderSnapshot result)
      exitWith $ case resultEnd result of
        EndLoadFailed _ -> ExitFailure 1
        EndFailed _ -> ExitFailure 1
        _ -> ExitSuccess

commandInfo :: ParserInfo Command
commandInfo =
  info
    (commands <**> helper)
    ( fullDesc
        <> progDesc "Debug a Haskell program through hdb, the debugger for GHC."
        <> failureCode 2
    )
  where
    commands =
      hsubparser $
        command
          "snapshot"
          ( info
              (SnapshotCommand <$> snapshotOptions)
              ( progDesc
                  "Run the program under hdb. Stop at breakpoints or exceptions, print the stack, \
                  \the local variables and the values of expressions, and end the session."
              )
          )
          <> command
            "mcp"
            ( info
                (pure McpCommand)
                ( progDesc
                    "Run the MCP server on stdio. It has one tool, snapshot, with the options of the \
                    \snapshot command. It uses hdb from PATH."
                )
            )

snapshotOptions :: Parser Options
snapshotOptions =
  Options
    <$> optional (strOption (long "project" <> metavar "DIR" <> help "The project folder (default: the current folder)"))
    <*> optional
      (strOption (long "entry" <> metavar "FILE" <> help "The file with main (default: app/Main.hs, else Main.hs)"))
    <*> many (strOption (long "arg" <> metavar "ARG" <> help "An argument for the program. Repeat it for more."))
    <*> many
      ( strOption
          ( long "break"
              <> metavar "SPEC"
              <> help
                "A breakpoint: FILE:LINE [skip N] [if CONDITION], for example \"src/Main.hs:12 if n > 3\". \
                \Repeat it for more."
          )
      )
    <*> exceptionStops
    <*> many
      ( strOption
          (long "eval" <> metavar "EXPR" <> help "A Haskell expression to evaluate at each stop. Repeat it for more.")
      )
    <*> optional (option auto (long "stops" <> metavar "N" <> help "Stop at most N times (default: 1)"))
    <*> optional
      (option auto (long "timeout" <> metavar "SECONDS" <> help "Wait at most this long for each stop (default: 60)"))
    <*> optional
      ( option
          auto
          (long "load-timeout" <> metavar "SECONDS" <> help "Wait at most this long for hdb to load the project (default: 300)")
      )
    <*> optional (strOption (long "hdb" <> metavar "PATH" <> help "The hdb executable (default: hdb on PATH)"))
    <*> optional (strOption (long "trace" <> metavar "FILE" <> help "Write every DAP message to FILE"))
    <*> backend

backend :: Parser Backend
backend =
  option
    (eitherReader readBackend)
    ( long "backend"
        <> metavar "dap|script"
        <> value DapBackend
        <> help
          "How mistnet talks to hdb: dap (the default) or script. script is experimental. \
          \It needs an hdb with the script API, newer than 0.15.0.0."
    )
  where
    readBackend "dap" = Right DapBackend
    readBackend "script" = Right ScriptBackend
    readBackend other = Left ("unknown backend: " ++ other ++ ". Use dap or script.")

exceptionStops :: Parser ExceptionStops
exceptionStops =
  flag' UncaughtExceptions (long "break-on-error" <> help "Stop where the program throws an uncaught exception")
    <|> flag' AllExceptions (long "break-on-exception" <> help "Stop where the program throws any exception")
    <|> pure NoExceptionStops
