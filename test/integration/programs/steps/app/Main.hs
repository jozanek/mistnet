module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (unless, when)
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  putStrLn "start"
  r <- outer 3
  print r
  unless ("noloop" `elem` args) (loop 0)
  putStrLn "end"

outer :: Int -> IO Int
outer n = do
  let base = n * 10
  v <- inner base
  pure (v + 1)

inner :: Int -> IO Int
inner x = do
  let y = x + 2
  putStrLn ("inner " ++ show y)
  pure y

loop :: Int -> IO ()
loop i = do
  threadDelay 200000
  when (i `mod` 5 == 0) (putStrLn ("tick " ++ show i))
  loop (i + 1)
