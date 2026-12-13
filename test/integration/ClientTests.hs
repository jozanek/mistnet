{-# LANGUAGE OverloadedStrings #-}

-- | Talk to a real hdb. These tests need hdb 0.15.0.0 on PATH, and the GHC
-- 9.14.1 build that compiled hdb first on PATH.
module ClientTests (clientTests) where

import Control.Exception (bracket, finally)
import Control.Monad (unless)
import Data.Aeson (Value (..), object, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Mistnet.Dap.Client
import Mistnet.Dap.Message (Event (..))
import Mistnet.Hdb
import System.Directory (makeAbsolute)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

clientTests :: TestTree
clientTests =
  testGroup
    "Client"
    [ testCase "hdb runs a program to the end" $ do
        hdb <- findHdb Nothing >>= orFail
        root <- makeAbsolute "test/integration/programs/counter"
        withSystemTempDirectory "mistnet-test" $ \tmp ->
          bracket (startHdb hdb root (tmp </> "hdb.log")) stopHdb $ \p -> do
            client <- connectClient Nothing (hdbPort p) 10 (hdbRunning p) >>= orFail
            flip finally (closeClient client) $ do
              _ <- request client 10 "initialize" initializeArguments >>= orFailWith
              launch <-
                sendRequest client "launch" (launchArguments root "app/Main.hs") >>= orFailWith
              _ <- awaitResponse client 60 True launch >>= orFailWith
              initialized <- nextEvent client 60 >>= orFailWith
              eventName initialized @?= "initialized"
              _ <-
                request client 300 "setExceptionBreakpoints" (object ["filters" .= ([] :: [Text])])
                  >>= orFailWith
              _ <- request client 30 "configurationDone" Null >>= orFailWith
              waitForTerminated client
              output <- outputSoFar client
              let programOutput =
                    T.concat
                      [ outputLineText line
                      | line <- output
                      , outputLineCategory line `elem` [Just "stdout", Just "stderr"]
                      ]
              assertBool
                ("program output: " ++ show programOutput ++ "\nall output: " ++ show output)
                ("total: 15" `T.isInfixOf` programOutput)
    ]

initializeArguments :: Value
initializeArguments =
  object
    [ "adapterID" .= ("haskell-debugger" :: Text)
    , "clientID" .= ("mistnet" :: Text)
    , "linesStartAt1" .= True
    , "columnsStartAt1" .= True
    , "pathFormat" .= ("path" :: Text)
    , "supportsRunInTerminalRequest" .= False
    ]

launchArguments :: FilePath -> FilePath -> Value
launchArguments root entry =
  object
    [ "request" .= ("launch" :: Text)
    , "projectRoot" .= root
    , "entryFile" .= (root </> entry)
    , "entryPoint" .= ("main" :: Text)
    , "entryArgs" .= ([] :: [Text])
    , "extraGhcArgs" .= ([] :: [Text])
    ]

waitForTerminated :: Client -> IO ()
waitForTerminated client = do
  event <- nextEvent client 60 >>= orFailWith
  unless (eventName event == "terminated") (waitForTerminated client)

orFail :: Either Text a -> IO a
orFail = either (assertFailure . T.unpack) pure

orFailWith :: Either ClientError a -> IO a
orFailWith = either (assertFailure . T.unpack . describeClientError) pure
