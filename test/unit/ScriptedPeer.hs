{-# LANGUAGE OverloadedStrings #-}

-- | A DAP peer in the test process. It listens on a local port and answers
-- from a script, so that a test can run the core against any behaviour of
-- hdb, also the behaviour that real hdb does not show on request.
--
-- A script is a list of steps. Each step waits for a request with its
-- command, and then does its actions: replies, events, or closing the
-- connection. The requests must come in the order of the script. A request
-- that the script does not expect gets a failed reply, and the peer
-- reports it ('peerReport'). So a test also checks that mistnet sends no
-- request that it should not send, for example no @disconnect@ while the
-- program runs.
module ScriptedPeer
  ( Action (..)
  , Step
  , Script
  , on
  , Peer
  , withPeer
  , peerConnector
  , peerRequests
  , peerReport
  ) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (MVar, newEmptyMVar, readMVar, tryPutMVar)
import Control.Exception (IOException, bracket, bracketOnError, catch, finally)
import Control.Monad (unless, when)
import Data.Aeson
import Data.Aeson.Types (parseMaybe)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Dap.Framing (encodeFrame, splitFrame)
import Mistnet.Run (Connector)
import Network.Socket qualified as N
import Network.Socket.ByteString (recv, sendAll)
import System.Timeout (timeout)

-- | What the peer does when it gets the request of a step.
data Action
  = -- | A reply that says success, with this body.
    Respond Value
  | -- | A reply that says failure, with this message.
    Refuse Text
  | -- | A reply that says failure, without a message.
    RefuseWithoutMessage
  | -- | An event with this name and body.
    Emit Text Value
  | -- | Run an action before the next step, for example waiting on an 'MVar'.
    Pause (IO ())
  | -- | Close the connection. The peer does nothing more.
    Hangup

-- | The peer waits for a request with this command, and does the actions.
data Step = Step Text [Action]

type Script = [Step]

on :: Text -> [Action] -> Step
on = Step

data State = State
  { stateLeft :: [Step]
  -- ^ The steps that no request has used yet.
  , stateSeen :: [(Text, Value)]
  -- ^ The requests so far: the command and the arguments. Newest first.
  , stateProblems :: [String]
  -- ^ Newest first.
  , stateSeq :: Int
  -- ^ The sequence number of the next message of the peer.
  }

data Peer = Peer
  { peerPort :: N.PortNumber
  , peerState :: IORef State
  , peerDone :: MVar ()
  -- ^ Full when the peer has stopped serving its connection.
  }

-- | Start a peer with the script. It stops when the action returns.
withPeer :: Script -> (Peer -> IO a) -> IO a
withPeer script action =
  bracket listenOnFreePort N.close $ \listener -> do
    port <- N.socketPort listener
    ref <- newIORef (State script [] [] 1)
    done <- newEmptyMVar
    bracket (forkIO (serve ref listener `finally` tryPutMVar done ())) killThread $ \_ ->
      action (Peer port ref done)

listenOnFreePort :: IO N.Socket
listenOnFreePort =
  bracketOnError (N.socket N.AF_INET N.Stream N.defaultProtocol) N.close $ \sock -> do
    N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
    N.listen sock 1
    pure sock

-- | A connector that gives the peer, in place of starting hdb.
peerConnector :: Peer -> Connector
peerConnector peer _ action = action (Right (peerPort peer, pure True))

-- | The requests that the peer got: the command and the arguments, in order.
peerRequests :: Peer -> IO [(Text, Value)]
peerRequests peer = reverse . stateSeen <$> readIORef (peerState peer)

-- | What went wrong in the script: a request that the script did not
-- expect, and steps that no request used. An empty list means that mistnet
-- sent exactly the requests of the script, up to a 'Hangup'. After it, the
-- peer reads nothing, so it does not see later requests.
--
-- Call it after the run. It waits until the connection has ended (for at
-- most 1 s), so that a request that mistnet sends without a wait for its
-- reply is counted too. The run closes the connection when it ends.
peerReport :: Peer -> IO [String]
peerReport peer = do
  _ <- timeout 1000000 (readMVar (peerDone peer))
  state <- readIORef (peerState peer)
  pure (reverse (stateProblems state) ++ map unused (stateLeft state))
  where
    unused (Step command _) = "mistnet did not send the request " ++ T.unpack command

serve :: IORef State -> N.Socket -> IO ()
serve ref listener = do
  (conn, _) <- N.accept listener
  (go conn BS.empty `catch` \(_ :: IOException) -> pure ()) `finally` N.close conn
  where
    go conn buffer = case splitFrame buffer of
      Left err -> addProblem ref ("bad message from mistnet: " ++ err)
      Right (Just (body, rest)) -> do
        keepGoing <- handle ref conn body
        when keepGoing (go conn rest)
      Right Nothing -> do
        chunk <- recv conn 65536
        unless (BS.null chunk) (go conn (buffer <> chunk))

-- | Answer one request. 'False' means that the connection is closed.
handle :: IORef State -> N.Socket -> ByteString -> IO Bool
handle ref conn body = case eitherDecodeStrict body >>= parse of
  Left err -> addProblem ref ("cannot read a message from mistnet: " ++ err) >> pure False
  Right (number, command, arguments) -> do
    actions <- atomicModifyIORef' ref (choose command arguments)
    perform ref conn number command actions
  where
    parse value = maybe (Left "it is no request") Right (parseMaybe request value)
    request = withObject "request" $ \o ->
      (,,) <$> o .: "seq" <*> o .: "command" <*> (fromMaybe Null <$> o .:? "arguments")

-- | Take the step for the request, and say what to do.
choose :: Text -> Value -> State -> (State, [Action])
choose command arguments state = case stateLeft state of
  Step expected actions : rest
    | expected == command -> (seen {stateLeft = rest}, actions)
    | otherwise -> (problem ("expected " ++ T.unpack expected) seen, [Refuse "unexpected request"])
  [] -> (problem "expected no more requests" seen, [Refuse "unexpected request"])
  where
    seen = state {stateSeen = (command, arguments) : stateSeen state}
    problem why s =
      s {stateProblems = ("got the request " ++ T.unpack command ++ ", " ++ why) : stateProblems s}

perform :: IORef State -> N.Socket -> Int -> Text -> [Action] -> IO Bool
perform _ _ _ _ [] = pure True
perform ref conn number command (action : rest) = case action of
  Respond responseBody -> send (response True [("body", responseBody)]) >> perform ref conn number command rest
  Refuse message -> send (response False [("message", String message)]) >> perform ref conn number command rest
  RefuseWithoutMessage -> send (response False []) >> perform ref conn number command rest
  Emit name eventBody ->
    send (\n -> object ["seq" .= n, "type" .= ("event" :: Text), "event" .= name, "body" .= eventBody])
      >> perform ref conn number command rest
  Pause wait -> wait >> perform ref conn number command rest
  Hangup -> pure False
  where
    response :: Bool -> [(Key, Value)] -> Int -> Value
    response success extra n =
      object $
        ["seq" .= n, "type" .= ("response" :: Text), "request_seq" .= number, "command" .= command, "success" .= success]
          ++ [key .= value | (key, value) <- extra]
    send build = do
      n <- atomicModifyIORef' ref (\s -> (s {stateSeq = stateSeq s + 1}, stateSeq s))
      sendAll conn (encodeFrame (build n))

addProblem :: IORef State -> String -> IO ()
addProblem ref why = atomicModifyIORef' ref (\s -> (s {stateProblems = why : stateProblems s}, ()))
