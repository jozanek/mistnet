module Main (main) where

main :: IO ()
main = do
  print (pick 1)
  print (chain 2)

pick :: Int -> Int
pick n =
  max
    n
    n

chain :: Int -> Maybe Int
chain n = step n
  >>= step

step :: Int -> Maybe Int
step n = Just (n + 1 + emptyCount ([] :: [Int]))

{-# NOINLINE emptyCount #-}
emptyCount :: [a] -> Int
emptyCount xs = length xs
