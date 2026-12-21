names :: [String]
names = ["yamamoto", "watanabe", "ito", "takahashi", "suzuki", "sato"]

insert :: String -> [String] -> [String]
insert name list = name : list

showList' :: [String] -> String
showList' = concatMap (++ " -> ")

main :: IO ()
main = do
  let steps = tail (scanl (flip insert) [] names)
  mapM_ (\(i, list) -> putStrLn ("step " ++ show i ++ ": " ++ showList' list)) (zip [0 :: Int ..] steps)
