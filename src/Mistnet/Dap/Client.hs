{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A small DAP client that talks to hdb over TCP.
--
-- Every wait has a timeout. When the connection to hdb closes, every wait
-- ends at once with 'Closed'. The errors are values: "Mistnet.Render"
-- writes their text.
module Mistnet.Dap.Client
  ( Client
  , ClientError (..)
  , CloseReason (..)
  , ConnectError (..)
  , OutputLine (..)
  , Seconds
  , replyTimeout
  , connectClient
  , closeClient
  , request
  , disconnect
  , sessionOver
  , exitCode
  , nextEvent
  , outputSoFar
  , cradleErrorOutput
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent
  ( MVar
  , ThreadId
  , forkIO
  , killThread
  , newEmptyMVar
  , newMVar
  , putMVar
  , threadDelay
  , tryReadMVar
  , withMVar
  )
import Control.Concurrent.STM
import Control.Exception (IOException, SomeException, catch, onException, try)
import Control.Monad (forM_, guard, void, when)
import Data.Aeson (Value, eitherDecodeStrict, encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Clock (getMonotonicTime)
import Mistnet.Dap.Framing (encodeFrame, splitFrame)
import Mistnet.Dap.Message
import Network.Socket qualified as N
import Network.Socket.ByteString (recv, sendAll)
import System.IO (Handle, IOMode (WriteMode), hClose, hFlush, openFile)
import System.Timeout (timeout)

type Seconds = Int

-- | The wait for the reply to a request that has no timeout of its own.
-- The project load and @disconnect@ have their own timeouts.
replyTimeout :: Seconds
replyTimeout = 30

-- | One piece of text from an @output@ event.
data OutputLine = OutputLine
  { outputLineCategory :: Maybe Text
  , outputLineText :: Text
  }
  deriving (Eq, Show)

data Client = Client
  { clientSocket :: N.Socket
  , clientNextSeq :: TVar Int
  , clientPending :: TVar (Map Int (TMVar Response))
  , clientEvents :: TQueue Event
  , clientOutput :: TVar [OutputLine]
  -- ^ Newest first.
  , clientClosed :: TVar (Maybe CloseReason)
  -- ^ Why the connection closed, if it did.
  , clientEnded :: TVar Bool
  -- ^ hdb sent a @terminated@ or an @exited@ event.
  , clientExitCode :: TVar (Maybe Int)
  -- ^ The code of the @exited@ event, if hdb sent one.
  , clientSendLock :: MVar ()
  , clientTrace :: Maybe (MVar Handle, Double)
  , clientReader :: MVar ThreadId
  }

data ClientError
  = -- | hdb did not answer the request (the command) within the time.
    NoReply Text Seconds
  | -- | hdb sent no event within the time.
    NoEvent Seconds
  | -- | The connection to hdb closed.
    Closed CloseReason
  | -- | The debug session ended before hdb sent the reply.
    Ended
  | -- | hdb answered with an error: the command, and hdb's message if it
    -- sent one.
    Failed Text (Maybe Text)
  deriving (Eq, Show)

-- | Why the connection to hdb closed. A text comes from an exception or
-- from a decoder (aeson's or mistnet's own).
data CloseReason
  = -- | mistnet could not send a message to hdb.
    SendFailed Text
  | -- | mistnet could not read from the connection.
    ReadFailed Text
  | -- | A message from hdb had a bad header.
    BadHeader Text
  | -- | mistnet could not decode a message from hdb.
    BadMessage Text
  | -- | hdb closed the connection.
    ClosedByHdb
  deriving (Eq, Show)

-- | Why mistnet could not connect to hdb.
data ConnectError
  = -- | hdb exited before it accepted a connection.
    HdbExited
  | -- | hdb did not accept a connection within the time.
    NotAccepted Seconds
  deriving (Eq, Show)

-- | hdb reports a failed load of the project (for example a @cabal@ error)
-- as the text of a Haskell record:
-- @CradleError {..., cradleErrorStderr = [...], ...}@. Return the output of
-- the failed command as lines of text. Leave out the entries that only
-- repeat the command and its environment. The result is 'Nothing' when the
-- message is not such a record, or when it has no other output.
cradleErrorOutput :: Text -> Maybe Text
cradleErrorOutput message = do
  guard ("CradleError" `T.isPrefixOf` message)
  -- Without the marker, the text after it is empty, and 'reads' finds no list.
  let (_, afterMarker) = T.breakOn marker message
  (entries, _) <- listToMaybe (reads (T.unpack (T.drop (T.length marker) afterMarker)) :: [([String], String)])
  let commandOutput = takeWhile (/= environmentHeader) (map T.pack entries)
      output = T.strip (T.unlines (concatMap T.lines (filter keep commandOutput)))
  guard (not (T.null output))
  Just output
  where
    marker = "cradleErrorStderr = "
    -- The variables that hie-bios set for the command come after this entry.
    environmentHeader = "Process Environment:"
    keep entry = not (any (`T.isPrefixOf` entry) ["Failed to run ", "Failed command: "])

-- | Connect to hdb on 127.0.0.1, and write every DAP message to the trace
-- file, if one is given.
--
-- hdb prints its "Running DAP server" line before it opens the port. So
-- retry until the timeout ends. Stop early when hdb exits.
connectClient :: Maybe FilePath -> N.PortNumber -> Seconds -> IO Bool -> IO (Either ConnectError Client)
connectClient traceFile port seconds hdbStillRunning = do
  deadline <- (+ fromIntegral seconds) <$> getMonotonicTime
  connected <- connectLoop deadline
  case connected of
    Left err -> pure (Left err)
    Right sock -> Right <$> newClient traceFile sock
  where
    connectLoop deadline = do
      attempt <- try (openConnection port)
      case attempt of
        Right sock -> pure (Right sock)
        Left (_ :: IOException) -> do
          running <- hdbStillRunning
          now <- getMonotonicTime
          if
            | not running -> pure (Left HdbExited)
            | now > deadline -> pure (Left (NotAccepted seconds))
            | otherwise -> threadDelay 100000 >> connectLoop deadline

openConnection :: N.PortNumber -> IO N.Socket
openConnection port = do
  sock <- N.socket N.AF_INET N.Stream N.defaultProtocol
  N.connect sock (N.SockAddrInet port (N.tupleToHostAddress (127, 0, 0, 1)))
    `onException` N.close sock
  pure sock

newClient :: Maybe FilePath -> N.Socket -> IO Client
newClient traceFile sock = do
  traceTarget <- case traceFile of
    Nothing -> pure Nothing
    Just path -> do
      handle <- openFile path WriteMode
      lock <- newMVar handle
      start <- getMonotonicTime
      pure (Just (lock, start))
  client <-
    Client sock
      <$> newTVarIO 1
      <*> newTVarIO Map.empty
      <*> newTQueueIO
      <*> newTVarIO []
      <*> newTVarIO Nothing
      <*> newTVarIO False
      <*> newTVarIO Nothing
      <*> newMVar ()
      <*> pure traceTarget
      <*> newEmptyMVar
  reader <- forkIO (readLoop client)
  putMVar (clientReader client) reader
  pure client

-- | Stop the reader thread, close the connection and the trace file.
closeClient :: Client -> IO ()
closeClient c = do
  tryReadMVar (clientReader c) >>= mapM_ killThread
  N.close (clientSocket c) `catch` \(_ :: IOException) -> pure ()
  forM_ (clientTrace c) $ \(lock, _) -> withMVar lock hClose

-- | Send a request, and wait for its reply. A failed reply is an error.
-- The wait ends early when the debug session ends.
request :: Client -> Seconds -> Text -> Value -> IO (Either ClientError Value)
request c seconds command arguments = exchange c seconds command arguments (endedError c)

-- | End the debug session and the program: send @disconnect@, and wait at
-- most 2 s for the reply. After the program ends, hdb still answers, so
-- this wait does not end when the debug session ends. hdb does not answer
-- while the program runs, while it loads the project, or after a compile
-- error: then the caller must not send it.
disconnect :: Client -> IO ()
disconnect c =
  -- 'retry' never ends the wait: only the reply, a closed connection or
  -- the timeout do.
  void (exchange c 2 "disconnect" (object ["restart" .= False, "terminateDebuggee" .= True]) retry)

-- | Send a request, and wait for its reply. A failed reply is an error.
-- The wait ends early when the connection closes, or when @alsoEnd@ gives
-- an error.
exchange ::
  Client -> Seconds -> Text -> Value -> STM (Either ClientError Response) -> IO (Either ClientError Value)
exchange c seconds command arguments alsoEnd = do
  seqNo <- nextSeq c
  var <- newEmptyTMVarIO
  atomically (modifyTVar' (clientPending c) (Map.insert seqNo var))
  sent <- try (sendMessage c (requestMessage seqNo command arguments))
  case sent of
    Left (e :: IOException) -> do
      atomically (modifyTVar' (clientPending c) (Map.delete seqNo))
      -- The connection is of no use now. If the reader saw it close before,
      -- its reason stays, and the caller gets that reason.
      markClosed c (SendFailed (tshow e))
      atomically (closedError c)
    Right () -> do
      result <-
        timeout (seconds * 1000000) . atomically $
          (Right <$> takeTMVar var) `orElse` closedError c `orElse` alsoEnd
      pure $ case result of
        Nothing -> Left (NoReply command seconds)
        Just (Left err) -> Left err
        Just (Right response)
          | responseSuccess response -> Right (responseBody response)
          | otherwise -> Left (Failed command (responseMessage response))

-- | Why hdb can do no more requests, except @disconnect@: 'Ended' when hdb
-- sent a @terminated@ or an @exited@ event, or 'Closed' when the connection
-- closed. When both happened, hdb ended the session first, so the result is
-- 'Ended'. 'Nothing' while the debug session goes on. This does not wait.
sessionOver :: Client -> IO (Maybe ClientError)
sessionOver c = atomically $ do
  ended <- readTVar (clientEnded c)
  closed <- readTVar (clientClosed c)
  pure ((Ended <$ guard ended) <|> (Closed <$> closed))

-- | The code of the @exited@ event, if hdb has sent one. hdb sends it just
-- after @terminated@, and before it reads the next request. So 'Nothing'
-- means that hdb sends no code only after the reply to 'disconnect'.
exitCode :: Client -> IO (Maybe Int)
exitCode = readTVarIO . clientExitCode

-- | Wait for the next event. Output events do not count: see 'outputSoFar'.
nextEvent :: Client -> Seconds -> IO (Either ClientError Event)
nextEvent c seconds = do
  result <-
    timeout (seconds * 1000000) . atomically $
      (Right <$> readTQueue (clientEvents c)) `orElse` closedError c
  pure (fromMaybe (Left (NoEvent seconds)) result)

-- | All output events so far, oldest first.
outputSoFar :: Client -> IO [OutputLine]
outputSoFar c = reverse <$> readTVarIO (clientOutput c)

closedError :: Client -> STM (Either ClientError a)
closedError c = readTVar (clientClosed c) >>= maybe retry (pure . Left . Closed)

endedError :: Client -> STM (Either ClientError a)
endedError c = readTVar (clientEnded c) >>= check >> pure (Left Ended)

readLoop :: Client -> IO ()
readLoop c =
  go BS.empty `catch` \(e :: SomeException) -> markClosed c (ReadFailed (tshow e))
  where
    go buffer =
      case splitFrame buffer of
        Left err -> markClosed c (BadHeader (T.pack err))
        Right (Just (body, rest)) -> do
          ok <- handleMessage c body
          when ok (go rest)
        Right Nothing -> do
          chunk <- recv (clientSocket c) 65536
          if BS.null chunk
            then markClosed c ClosedByHdb
            else go (buffer <> chunk)

-- | Handle one message from hdb. 'False' means that the connection cannot
-- continue.
handleMessage :: Client -> ByteString -> IO Bool
handleMessage c body =
  case eitherDecodeStrict body >>= \value -> (,) value <$> decodeIncoming value of
    Left err -> do
      markClosed c (BadMessage (T.pack err))
      pure False
    Right (value, message) -> do
      traceMessage c "<-" value
      dispatch message
      pure True
  where
    dispatch (IncomingResponse response) = atomically $ do
      pending <- readTVar (clientPending c)
      forM_ (Map.lookup (responseRequestSeq response) pending) $ \var -> do
        putTMVar var response
        writeTVar (clientPending c) (Map.delete (responseRequestSeq response) pending)
    dispatch (IncomingEvent event)
      | eventName event == "output" =
          forM_ (fromBody (eventBody event)) $ \(OutputBody category text) ->
            atomically (modifyTVar' (clientOutput c) (OutputLine category text :))
      | otherwise = atomically $ do
          when (eventName event `elem` ["terminated", "exited"]) (writeTVar (clientEnded c) True)
          when (eventName event == "exited") $
            forM_ (fromBody (eventBody event)) (writeTVar (clientExitCode c) . Just . exitedCode)
          writeTQueue (clientEvents c) event
    dispatch (IncomingRequest seqNo command) = do
      replySeq <- nextSeq c
      sendMessage c (errorResponseMessage replySeq seqNo command "mistnet does not support this request")

sendMessage :: Client -> Value -> IO ()
sendMessage c value = withMVar (clientSendLock c) $ \() -> do
  traceMessage c "->" value
  sendAll (clientSocket c) (encodeFrame value)

nextSeq :: Client -> IO Int
nextSeq c = atomically (stateTVar (clientNextSeq c) (\n -> (n, n + 1)))

markClosed :: Client -> CloseReason -> IO ()
markClosed c why = atomically (modifyTVar' (clientClosed c) (Just . fromMaybe why))

traceMessage :: Client -> Text -> Value -> IO ()
traceMessage c direction value =
  forM_ (clientTrace c) $ \(lock, start) -> withMVar lock $ \handle -> do
    now <- getMonotonicTime
    BL.hPut handle (encode (object ["t" .= (now - start), "dir" .= direction, "msg" .= value]) <> "\n")
    hFlush handle

tshow :: Show a => a -> Text
tshow = T.pack . show
