-- | Stop hdb when a signal stops mistnet.
--
-- On SIGTERM, a GHC program ends at once, and no cleanup code runs. On
-- SIGINT, GHC throws 'UserInterrupt' to the main thread only, but the MCP
-- server runs each tool call in its own thread. In both cases hdb keeps
-- running.
--
-- So mistnet handles both signals itself. It throws an exception to every
-- thread that runs a snapshot, and waits until they have stopped hdb. Then
-- it throws the exception to the main thread.
module Mistnet.Signals
  ( Terminated (..)
  , installSignalHandlers
  , stopOnSignal
  ) where

import Control.Concurrent (ThreadId, myThreadId, throwTo)
import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, readTVar, throwSTM, writeTVar)
import Control.Exception
  ( AsyncException (UserInterrupt)
  , Exception (..)
  , SomeException
  , asyncExceptionFromException
  , asyncExceptionToException
  , bracket_
  )
import Control.Monad (unless, void, when)
import Data.Foldable (for_)
import Data.Set (Set)
import Data.Set qualified as Set
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Signals (Handler (Catch), installHandler, sigINT, sigTERM)
import System.Timeout (timeout)

-- | The exception for SIGTERM.
data Terminated = Terminated
  deriving (Show)

instance Exception Terminated where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

data Snapshots = Snapshots
  { snapshotsStopping :: Bool
  , snapshotsThreads :: Set ThreadId
  }

-- | The threads that run a snapshot now. The signal handler needs them, and
-- the MCP server gives no other way to reach them.
snapshots :: TVar Snapshots
snapshots = unsafePerformIO (newTVarIO (Snapshots False Set.empty))
{-# NOINLINE snapshots #-}

-- | Run a snapshot. On SIGTERM or SIGINT, its thread gets the exception of
-- the signal, so that its cleanup code stops hdb. After a signal, a new
-- snapshot does not start.
stopOnSignal :: IO a -> IO a
stopOnSignal action = do
  me <- myThreadId
  bracket_ (add me) (remove me) action
  where
    add me = atomically $ do
      s <- readTVar snapshots
      when (snapshotsStopping s) (throwSTM Terminated)
      writeTVar snapshots s {snapshotsThreads = Set.insert me (snapshotsThreads s)}
    remove me =
      atomically (modifyTVar' snapshots (\s -> s {snapshotsThreads = Set.delete me (snapshotsThreads s)}))

-- | Handle SIGTERM and SIGINT. Call it first in the main thread.
installSignalHandlers :: IO ()
installSignalHandlers = do
  mainThread <- myThreadId
  for_ [(sigTERM, toException Terminated), (sigINT, toException UserInterrupt)] $ \(signal, e) ->
    void (installHandler signal (Catch (stopAll mainThread e)) Nothing)

-- | Throw the exception to every snapshot thread, and wait at most 10
-- seconds until they have stopped hdb. Then throw it to the main thread,
-- unless the main thread runs a snapshot itself. Later signals do nothing,
-- so that the cleanup can finish.
stopAll :: ThreadId -> SomeException -> IO ()
stopAll mainThread e = do
  (first, threads) <- atomically $ do
    s <- readTVar snapshots
    writeTVar snapshots s {snapshotsStopping = True}
    pure (not (snapshotsStopping s), snapshotsThreads s)
  when first $ do
    for_ threads (`throwTo` e)
    _ <- timeout 10000000 (atomically (readTVar snapshots >>= check . Set.null . snapshotsThreads))
    unless (mainThread `Set.member` threads) (throwTo mainThread e)
