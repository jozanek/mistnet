module Main (main) where

main :: IO ()
main = do
  putStrLn "looking for the first even number"
  print (firstEven [1, 3, 5])

firstEven :: [Int] -> Int
firstEven xs = head (filter even xs)
