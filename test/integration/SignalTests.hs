{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Stop mistnet with a signal during a snapshot. mistnet must stop hdb
-- before it exits.
--
-- hdb is a child process of mistnet. The tests find it with @pgrep -P@.
-- When a test fails, it kills the hdb processes that it found.
module SignalTests (signalTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Control.Monad (filterM, unless, void)
import Data.Aeson (object, (.=))
import Data.ByteString qualified as BS
import Data.Text (Text)
import McpTests (Server (..), handshake, send)
import MistnetProcess (mistnetProcess)
import System.Directory (doesFileExist, makeAbsolute)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (Handle, IOMode (WriteMode), openFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Signals (Signal, nullSignal, sigINT, sigKILL, sigTERM, signalProcess)
import System.Posix.Types (ProcessID)
import System.Process
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

signalTests :: TestTree
signalTests =
  testGroup
    "Signals"
    [ testCase "SIGTERM during a CLI snapshot stops hdb" $ do
        root <- makeAbsolute "test/integration/programs/idle"
        withSystemTempDirectory "mistnet-test" $ \tmp -> do
          let trace = tmp </> "trace.jsonl"
          withAgent ["snapshot", "--project", root, "--timeout", "120", "--trace", trace] $ \agent _ -> do
            -- Wait until the program runs: it prints "waiting", and then it
            -- waits.
            waitFor "the program output in the trace" (traceContains trace "waiting")
            stopAndCheck agent sigTERM (ExitFailure 143)
    , testCase "SIGTERM during an MCP tool call stops hdb" $
        mcpToolCall sigTERM (ExitFailure 143)
    , -- After the cleanup, GHC ends the program with SIGINT. So the exit
      -- code is -2.
      testCase "SIGINT during an MCP tool call stops hdb" $
        mcpToolCall sigINT (ExitFailure (-2))
    ]

-- | Start a snapshot of the idle program through the MCP server. Then send
-- the signal.
mcpToolCall :: Signal -> ExitCode -> Assertion
mcpToolCall signal expected = do
  root <- makeAbsolute "test/integration/programs/idle"
  withAgent ["mcp"] $ \agent (input, output) -> do
    let server = Server input output
    handshake server
    send server $
      object
        [ "jsonrpc" .= ("2.0" :: Text)
        , "id" .= (2 :: Int)
        , "method" .= ("tools/call" :: Text)
        , "params"
            .= object
              ["name" .= ("snapshot" :: Text), "arguments" .= object ["project" .= root, "timeout" .= (120 :: Int)]]
        ]
    pid <- agentPid agent
    waitFor "hdb" (not . null <$> childPids pid)
    -- hdb loads the program in a few seconds, so the program may run now.
    -- The test does not depend on this: mistnet must stop hdb in every
    -- phase.
    threadDelay 3000000
    stopAndCheck agent signal expected

-- | Run mistnet with pipes for stdin and stdout. At the end, kill it and
-- its child processes, also when the test fails.
withAgent :: [String] -> (ProcessHandle -> (Handle, Handle) -> IO a) -> IO a
withAgent arguments action = do
  devNull <- openFile "/dev/null" WriteMode
  agentProcess <- mistnetProcess arguments
  bracket
    ( createProcess
        agentProcess {std_in = CreatePipe, std_out = CreatePipe, std_err = UseHandle devNull}
    )
    (\(_, _, _, agent) -> killAll agent)
    $ \case
      (Just input, Just output, _, agent) -> action agent (input, output)
      _ -> assertFailure "cannot start mistnet"
  where
    killAll agent = do
      getPid agent >>= mapM_ (\pid -> childPids pid >>= mapM_ kill >> kill pid)
      void (waitForProcess agent)

-- | Send the signal to mistnet. mistnet must stop hdb, and then exit
-- with the expected exit code.
stopAndCheck :: ProcessHandle -> Signal -> ExitCode -> Assertion
stopAndCheck agent signal expected = do
  pid <- agentPid agent
  hdbs <- childPids pid
  assertBool "hdb does not run as a child of mistnet" (not (null hdbs))
  signalProcess signal pid
  code <- timeout 30000000 (waitForProcess agent)
  running <- stillRunning (50 :: Int) hdbs
  mapM_ kill running
  assertBool ("hdb still runs after mistnet exited: " ++ show running) (null running)
  code @?= Just expected
  where
    -- Wait at most n times 0.1 s until the processes have exited. Return the
    -- processes that still run.
    stillRunning n pids = do
      running <- filterM isRunning pids
      if null running || n <= 0
        then pure running
        else threadDelay 100000 >> stillRunning (n - 1) running
    isRunning p = either (\(_ :: IOException) -> False) (const True) <$> try (signalProcess nullSignal p)

agentPid :: ProcessHandle -> IO ProcessID
agentPid agent = getPid agent >>= maybe (assertFailure "mistnet has exited") pure

-- | The child processes of a process.
childPids :: ProcessID -> IO [ProcessID]
childPids pid = do
  (_, out, _) <- readProcessWithExitCode "pgrep" ["-P", show pid] ""
  pure (map read (lines out))

kill :: ProcessID -> IO ()
kill pid = void (try (signalProcess sigKILL pid) :: IO (Either IOException ()))

traceContains :: FilePath -> BS.ByteString -> IO Bool
traceContains path text = do
  exists <- doesFileExist path
  if exists then BS.isInfixOf text <$> BS.readFile path else pure False

-- | Check the condition every 0.1 s, for at most 120 s.
waitFor :: String -> IO Bool -> Assertion
waitFor what condition = go (1200 :: Int)
  where
    go 0 = assertFailure ("waited 120 s for " ++ what)
    go n = do
      done <- condition
      unless done (threadDelay 100000 >> go (n - 1))
