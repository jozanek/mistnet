module Main (main) where

main :: IO ()
main = do
  print (area 3)
  print (scaled (area 4))

area :: Int -> Int
area r = doubled + 1
  where
    unused = length (show (r * 7))
    doubled = r * 2

scaled :: Int -> Int
scaled r = let unused = r * 7 in r
  + 1
