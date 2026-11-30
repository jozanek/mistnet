{-# LANGUAGE OverloadedStrings #-}

-- | Message framing for the Debug Adapter Protocol (DAP).
--
-- A DAP message is a header and a JSON body:
--
-- > Content-Length: 22\r\n\r\n{"seq":1,"type":"..."}
module Mistnet.Dap.Framing
  ( encodeFrame
  , splitFrame
  ) where

import Data.Aeson (Value, encode)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Char (isDigit, toLower)

-- | The bytes of one message: the header and the JSON body.
encodeFrame :: Value -> ByteString
encodeFrame value =
  BC.pack ("Content-Length: " ++ show (BS.length body) ++ "\r\n\r\n") <> body
  where
    body = BL.toStrict (encode value)

-- | Take the first complete message from a buffer.
--
-- * @Right Nothing@: the buffer does not hold a complete message yet.
-- * @Right (Just (body, rest))@: the JSON body of the first message, and the
--   bytes after it.
-- * @Left err@: the header has no valid @Content-Length@.
splitFrame :: ByteString -> Either String (Maybe (ByteString, ByteString))
splitFrame buffer
  | BS.null rest = Right Nothing
  | otherwise = do
      len <- contentLength header
      let afterHeader = BS.drop 4 rest
      pure $
        if BS.length afterHeader < len
          then Nothing
          else Just (BS.splitAt len afterHeader)
  where
    (header, rest) = BS.breakSubstring "\r\n\r\n" buffer

-- | The value of the @Content-Length@ header. Other headers are ignored.
contentLength :: ByteString -> Either String Int
contentLength header =
  case [value | line <- BC.lines header, Just value <- [lengthField line]] of
    [value] | not (BS.null value), BC.all isDigit value -> Right (read (BC.unpack value))
    _ -> Left ("no valid Content-Length in the DAP header " ++ show header)
  where
    lengthField line =
      let (name, value) = BC.break (== ':') (BC.filter (/= '\r') line)
       in if map toLower (BC.unpack name) == "content-length" && not (BS.null value)
            then Just (BC.strip (BS.drop 1 value))
            else Nothing
