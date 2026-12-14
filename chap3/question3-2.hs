main :: IO ()
main = do
  n : v : rest <- map read . words <$> getContents :: IO [Int]
  let a = take n rest
  print (length (filter (== v) a))
