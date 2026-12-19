{-# LANGUAGE OverloadedStrings #-}

-- | The DAP messages that mistnet sends and reads.
--
-- mistnet decodes only the fields that it uses, and it ignores other
-- fields. So a newer hdb can add fields without breaking mistnet.
module Mistnet.Dap.Message
  ( -- * Messages
    Incoming (..)
  , Response (..)
  , Event (..)
  , decodeIncoming
  , requestMessage
  , errorResponseMessage

    -- * Bodies
  , StoppedBody (..)
  , OutputBody (..)
  , ExitedBody (..)
  , BreakpointResult (..)
  , BreakpointLocation (..)
  , StackFrame (..)
  , Scope (..)
  , Variable (..)
  , EvaluateResult (..)
  , ExceptionInfo (..)
  , fromBody
  , fieldOf
  ) where

import Data.Aeson
import Data.Aeson.Types (parseEither)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

-- | A message from hdb.
data Incoming
  = IncomingResponse Response
  | IncomingEvent Event
  | -- | A request from hdb to mistnet: its sequence number and command.
    IncomingRequest Int Text
  deriving (Eq, Show)

data Response = Response
  { responseRequestSeq :: Int
  , responseCommand :: Text
  , responseSuccess :: Bool
  , responseMessage :: Maybe Text
  , responseBody :: Value
  }
  deriving (Eq, Show)

data Event = Event
  { eventName :: Text
  , eventBody :: Value
  }
  deriving (Eq, Show)

decodeIncoming :: Value -> Either String Incoming
decodeIncoming = parseEither $ withObject "DAP message" $ \o -> do
  kind <- o .: "type"
  case kind :: Text of
    "response" ->
      fmap IncomingResponse $
        Response
          <$> o .: "request_seq"
          <*> o .: "command"
          <*> o .: "success"
          <*> o .:? "message"
          <*> (fromMaybe Null <$> o .:? "body")
    "event" ->
      fmap IncomingEvent $
        Event <$> o .: "event" <*> (fromMaybe Null <$> o .:? "body")
    "request" -> IncomingRequest <$> o .: "seq" <*> o .: "command"
    other -> fail ("unknown DAP message type " ++ show other)

-- | A request. 'Null' arguments mean a request without arguments.
requestMessage :: Int -> Text -> Value -> Value
requestMessage seqNo command arguments =
  object $
    ["seq" .= seqNo, "type" .= ("request" :: Text), "command" .= command]
      ++ ["arguments" .= arguments | arguments /= Null]

-- | A failure response to a request from hdb.
errorResponseMessage :: Int -> Int -> Text -> Text -> Value
errorResponseMessage seqNo requestSeq command message =
  object
    [ "seq" .= seqNo
    , "type" .= ("response" :: Text)
    , "request_seq" .= requestSeq
    , "command" .= command
    , "success" .= False
    , "message" .= message
    ]

-- | Decode a whole body.
fromBody :: FromJSON a => Value -> Either String a
fromBody = parseEither parseJSON

-- | Decode one field of a body, for example the @stackFrames@ field.
fieldOf :: FromJSON a => Key -> Value -> Either String a
fieldOf key = parseEither (withObject "body" (.: key))

-- | The body of a @stopped@ event.
data StoppedBody = StoppedBody
  { stoppedReason :: Text
  , stoppedThreadId :: Maybe Int
  , stoppedDescription :: Maybe Text
  }
  deriving (Eq, Show)

instance FromJSON StoppedBody where
  parseJSON = withObject "stopped" $ \o ->
    StoppedBody <$> o .: "reason" <*> o .:? "threadId" <*> o .:? "description"

-- | The body of an @output@ event.
data OutputBody = OutputBody
  { outputCategory :: Maybe Text
  , outputText :: Text
  }
  deriving (Eq, Show)

instance FromJSON OutputBody where
  parseJSON = withObject "output" $ \o ->
    OutputBody <$> o .:? "category" <*> o .: "output"

-- | The body of an @exited@ event.
newtype ExitedBody = ExitedBody {exitedCode :: Int}
  deriving (Eq, Show)

instance FromJSON ExitedBody where
  parseJSON = withObject "exited" $ \o -> ExitedBody <$> o .: "exitCode"

-- | One breakpoint in the reply to @setBreakpoints@.
data BreakpointResult = BreakpointResult
  { breakpointResultVerified :: Bool
  , breakpointResultLine :: Maybe Int
  , breakpointResultMessage :: Maybe Text
  }
  deriving (Eq, Show)

instance FromJSON BreakpointResult where
  parseJSON = withObject "breakpoint" $ \o ->
    BreakpointResult <$> o .: "verified" <*> o .:? "line" <*> o .:? "message"

-- | One location in the reply to @breakpointLocations@: the line where hdb
-- can stop for the requested line.
newtype BreakpointLocation = BreakpointLocation {locationLine :: Int}
  deriving (Eq, Show)

instance FromJSON BreakpointLocation where
  parseJSON = withObject "location" $ \o -> BreakpointLocation <$> o .: "line"

data StackFrame = StackFrame
  { frameId :: Int
  , frameName :: Text
  , framePath :: Maybe FilePath
  , frameLine :: Int
  , frameColumn :: Int
  }
  deriving (Eq, Show)

instance FromJSON StackFrame where
  parseJSON = withObject "stack frame" $ \o -> do
    source <- o .:? "source"
    path <- maybe (pure Nothing) (.:? "path") source
    StackFrame <$> o .: "id" <*> o .: "name" <*> pure path <*> o .: "line" <*> o .: "column"

data Scope = Scope
  { scopeName :: Text
  , scopeReference :: Int
  , scopeExpensive :: Bool
  }
  deriving (Eq, Show)

instance FromJSON Scope where
  parseJSON = withObject "scope" $ \o ->
    Scope <$> o .: "name" <*> o .: "variablesReference" <*> o .:? "expensive" .!= False

data Variable = Variable
  { variableName :: Text
  , variableType :: Maybe Text
  , variableValue :: Text
  , variableLazy :: Bool
  -- ^ The value is not evaluated yet.
  }
  deriving (Eq, Show)

instance FromJSON Variable where
  parseJSON = withObject "variable" $ \o -> do
    hint <- o .:? "presentationHint"
    lazy <- maybe (pure Nothing) (.:? "lazy") hint
    Variable <$> o .: "name" <*> o .:? "type" <*> o .: "value" <*> pure (fromMaybe False lazy)

-- | The body of the reply to @evaluate@.
data EvaluateResult = EvaluateResult
  { evaluateResult :: Text
  , evaluateType :: Maybe Text
  , evaluateReference :: Int
  -- ^ The reference that expands the value, or 0. See @fromEvaluateResult@
  -- in "Mistnet.Run.Types" for what 0 means.
  }
  deriving (Eq, Show)

instance FromJSON EvaluateResult where
  parseJSON = withObject "evaluate" $ \o ->
    EvaluateResult <$> o .: "result" <*> o .:? "type" <*> o .: "variablesReference"

-- | The body of the reply to @exceptionInfo@.
data ExceptionInfo = ExceptionInfo
  { exceptionId :: Text
  , exceptionDescription :: Maybe Text
  , exceptionStackTrace :: Maybe Text
  -- ^ The call stack of the exception, as hdb prints it.
  }
  deriving (Eq, Show)

instance FromJSON ExceptionInfo where
  parseJSON = withObject "exceptionInfo" $ \o -> do
    details <- o .:? "details"
    trace <- maybe (pure Nothing) (.:? "stackTrace") details
    ExceptionInfo <$> o .: "exceptionId" <*> o .:? "description" <*> pure trace
