main :: IO ()
main = do
  n : rest <- map read . words <$> getContents :: IO [Int]
  let a = take n rest
  print (maximum a - minimum a)
