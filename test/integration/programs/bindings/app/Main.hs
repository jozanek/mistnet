module Main (main) where

main :: IO ()
main = do
  print (area 3)
  print (area 4)

area :: Int -> Int
area r = doubled + 1
  where
    unused = length (show (r * 7))
    doubled = r * 2
