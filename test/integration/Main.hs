module Main (main) where

import ClientTests (clientTests)
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main = defaultMain (testGroup "integration" [clientTests])
