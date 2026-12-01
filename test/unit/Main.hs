module Main (main) where

import FramingTests (framingTests)
import MessageTests (messageTests)
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main = defaultMain (testGroup "unit" [framingTests, messageTests])
