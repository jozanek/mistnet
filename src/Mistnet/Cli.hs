{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The command line of mistnet.
module Mistnet.Cli
  ( main
  , Command (..)
  , commandInfo
  ) where

import Control.Exception (catch)
import Data.Text.IO qualified as TIO
import Data.Version (showVersion)
import Mistnet.Mcp (runMcpServer)
import Mistnet.Options
import Mistnet.Render (renderSnapshot)
import Mistnet.Run.Types
import Mistnet.Signals (Terminated (..), installSignalHandlers)
import Mistnet.Snapshot
import Options.Applicative
import Paths_mistnet qualified
import System.Exit (ExitCode (..), exitWith)
import System.IO (hSetEncoding, stderr, stdout, utf8)

data Command
  = SnapshotCommand SnapshotOptions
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

runSnapshotCommand :: SnapshotOptions -> IO ()
runSnapshotCommand options = do
  built <- buildSnapshotRequest options
  case built of
    Left problem -> do
      TIO.hPutStrLn stderr ("mistnet: " <> problem)
      exitWith (ExitFailure 2)
    Right req -> do
      result <- runSnapshot req
      TIO.putStr (renderSnapshot result)
      exitWith (if snapshotFailed (resultEnd result) then ExitFailure 1 else ExitSuccess)

commandInfo :: ParserInfo Command
commandInfo =
  info
    (commands <**> simpleVersioner ("mistnet " <> showVersion Paths_mistnet.version) <**> helper)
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
                    "Run the MCP server on stdio. It has the tool snapshot and the tools of a debug \
                    \session. It uses hdb from PATH."
                )
            )

-- | The flags of @mistnet snapshot@. Their order here is their order in the
-- help. Each value goes to its option by name.
snapshotOptions :: Parser SnapshotOptions
snapshotOptions = do
  project <-
    optional (strOption (long "project" <> metavar "DIR" <> help "The project folder (default: the current folder)"))
  entry <-
    optional
      (strOption (long "entry" <> metavar "FILE" <> help "The file with main (default: app/Main.hs, else Main.hs)"))
  args <- many (strOption (long "arg" <> metavar "ARG" <> help "An argument for the program. Repeat it for more."))
  breakpoints <-
    many
      ( strOption
          ( long "break"
              <> metavar "SPEC"
              <> help
                "A breakpoint: FILE:LINE [skip N] [if CONDITION], for example \"src/Main.hs:12 if n > 3\". \
                \Repeat it for more."
          )
      )
  exceptions <- exceptionStops
  expressions <-
    many
      ( strOption
          (long "eval" <> metavar "EXPR" <> help "A Haskell expression to evaluate at each stop. Repeat it for more.")
      )
  stops <- optional (option auto (long "stops" <> metavar "N" <> help "Stop at most N times (default: 1)"))
  timeout <-
    optional
      (option auto (long "timeout" <> metavar "SECONDS" <> help "Wait at most this long for each stop (default: 60)"))
  loadTimeout <-
    optional
      ( option
          auto
          (long "load-timeout" <> metavar "SECONDS" <> help "Wait at most this long for hdb to load the project (default: 300)")
      )
  hdb <- optional (strOption (long "hdb" <> metavar "PATH" <> help "The hdb executable (default: hdb on PATH)"))
  trace <- optional (strOption (long "trace" <> metavar "FILE" <> help "Write every DAP message to FILE"))
  pure
    SnapshotOptions
      { snapshotRunOptions =
          RunOptions
            { optionsProject = project
            , optionsEntry = entry
            , optionsArgs = args
            , optionsBreakpoints = breakpoints
            , optionsExceptions = exceptions
            , optionsExpressions = expressions
            , optionsTimeout = timeout
            , optionsLoadTimeout = loadTimeout
            , optionsHdb = hdb
            , optionsTrace = trace
            }
      , snapshotStops = stops
      }

exceptionStops :: Parser ExceptionStops
exceptionStops =
  flag' UncaughtExceptions (long "break-on-error" <> help "Stop where the program throws an uncaught exception")
    <|> flag' AllExceptions (long "break-on-exception" <> help "Stop where the program throws any exception")
    <|> pure NoExceptionStops
