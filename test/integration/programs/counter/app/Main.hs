module Main (main) where

data Item = Item {itemName :: String, itemPrice :: Int}

main :: IO ()
main = do
  putStrLn "start"
  mapM_ report items
  putStrLn ("total: " ++ show (sum (map itemPrice items)))

items :: [Item]
items = [Item "apple" 3, Item "bread" 5, Item "cheese" 7]

report :: Item -> IO ()
report item = do
  let doubled = itemPrice item * 2
  putStrLn (itemName item ++ ": " ++ show doubled)
