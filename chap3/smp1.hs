main :: IO ()
main = do
  n : v : rest <- map read . words <$> getContents :: IO [Int]
  let a = take n rest
  putStrLn (if v `elem` a then "Yes" else "No")
