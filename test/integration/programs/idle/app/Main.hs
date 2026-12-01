module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (forever)

main :: IO ()
main = do
  putStrLn "waiting"
  forever (threadDelay 100000)
