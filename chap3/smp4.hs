import Data.List (foldl')

inf :: Int
inf = 20000000

main :: IO ()
main = do
  n : k : rest <- map read . words <$> getContents :: IO [Int]
  let a = take n rest
      b = take n (drop n rest)

  let sums = [x + y | x <- a, y <- b, x + y >= k]
  print (foldl' min inf sums)
