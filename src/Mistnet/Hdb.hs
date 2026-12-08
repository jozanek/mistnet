{-# LANGUAGE OverloadedStrings #-}

-- | Start and stop the hdb DAP server.
module Mistnet.Hdb
  ( HdbProcess
  , hdbPort
  , findHdb
  , startHdb
  , startHdbCli
  , stopHdb
  , hdbRunning
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, uninterruptibleMask_)
import Control.Monad (unless, void, when)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Network.Socket qualified as N
import System.Directory (doesFileExist, findExecutable)
import System.Environment (getEnvironment)
import System.IO (Handle, IOMode (WriteMode), openFile)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process

data HdbProcess = HdbProcess
  { hdbHandle :: ProcessHandle
  , hdbPort :: N.PortNumber
  }

-- | Find the hdb executable: the given path, or @hdb@ on PATH.
findHdb :: Maybe FilePath -> IO (Either Text FilePath)
findHdb (Just path) = do
  exists <- doesFileExist path
  if exists
    then pure (Right path)
    else maybe (Left ("cannot find hdb at " <> T.pack path)) Right <$> findExecutable path
findHdb Nothing =
  maybe (Left "cannot find hdb on PATH. Install hdb 0.15.0.0, or give the path to hdb.") Right
    <$> findExecutable "hdb"

-- | A TCP port on 127.0.0.1 that is free now.
freePort :: IO N.PortNumber
freePort =
  bracket (N.socket N.AF_INET N.Stream N.defaultProtocol) N.close $ \sock -> do
    N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
    N.socketPort sock

-- | Start @hdb server@ in the project folder.
--
-- * hdb listens on 127.0.0.1 only (@DAP_HOST@). @DAP_PORT@ is removed,
--   because it wins over @--port@.
-- * @-v 0@ stops hdb from logging every DAP message.
-- * stdout and stderr go to the log file, so that no pipe can fill up.
startHdb :: FilePath -> FilePath -> FilePath -> IO HdbProcess
startHdb hdb projectRoot logFile = do
  port <- freePort
  environment <- getEnvironment
  logHandle <- openFile logFile WriteMode
  let environment' =
        ("DAP_HOST", "127.0.0.1")
          : [entry | entry@(name, _) <- environment, name `notElem` ["DAP_HOST", "DAP_PORT"]]
  (_, _, _, handle) <-
    createProcess
      (proc hdb ["server", "--port", show port, "-v", "0"])
        { cwd = Just projectRoot
        , env = Just environment'
        , std_in = NoStream
        , std_out = UseHandle logHandle
        , std_err = UseHandle logHandle
        }
  pure (HdbProcess handle port)

-- | Start @hdb cli@ in the project folder, with the entry file and the
-- extra GHC arguments. The caller writes the commands to the returned
-- handle. stdout and stderr go to the log file, as for 'startHdb'.
--
-- @hdb cli@ opens no port, so 'hdbPort' is 0.
startHdbCli :: FilePath -> FilePath -> FilePath -> [String] -> FilePath -> IO (HdbProcess, Handle)
startHdbCli hdb projectRoot entryFile ghcArgs logFile = do
  logHandle <- openFile logFile WriteMode
  (Just stdinHandle, _, _, handle) <-
    createProcess
      (proc hdb (["cli", "-v", "0", entryFile] ++ concat [["--extra-ghc-args", arg] | arg <- ghcArgs]))
        { cwd = Just projectRoot
        , std_in = CreatePipe
        , std_out = UseHandle logHandle
        , std_err = UseHandle logHandle
        }
  pure (HdbProcess handle 0, stdinHandle)

hdbRunning :: HdbProcess -> IO Bool
hdbRunning p = isNothing <$> getProcessExitCode (hdbHandle p)

-- | Stop hdb. @hdb server@ keeps running after the client disconnects, so
-- send SIGTERM. While the program runs, hdb does not react to SIGTERM. So if
-- hdb still runs after 2 seconds, send SIGKILL.
--
-- No exception can stop this halfway, for example after a signal
-- ("Mistnet.Signals"). It takes at most about 2 seconds.
stopHdb :: HdbProcess -> IO ()
stopHdb p = uninterruptibleMask_ $ do
  running <- hdbRunning p
  when running $ do
    terminateProcess (hdbHandle p)
    exited <- waitForExit (20 :: Int)
    unless exited $ do
      getPid (hdbHandle p) >>= mapM_ (signalProcess sigKILL)
      void (waitForProcess (hdbHandle p))
  where
    -- Check every 0.1 seconds, at most n times.
    waitForExit 0 = pure False
    waitForExit n = do
      running <- hdbRunning p
      if running then threadDelay 100000 >> waitForExit (n - 1) else pure True
