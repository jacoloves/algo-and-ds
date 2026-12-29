import Data.List (delete)

names :: [String]
names = ["yamamoto", "watanabe", "ito", "takahashi", "suzuki", "sato"]

insert :: String -> [String] -> [String]
insert name list = name : list

erase :: String -> [String] -> [String]
erase = delete

showList' :: [String] -> String
showList' = concatMap (++ " -> ")

main :: IO ()
main = do
  let list = foldl (flip insert) [] names
  putStrLn ("before: " ++ showList' list)
  putStrLn ("after: " ++ showList' (erase "watanabe" list))
