import Data.List (sort)

countPairs :: [Int] -> [Int] -> Int
countPairs as bs = go 0 (sort as) (sort bs)
 where
  go :: Int -> [Int] -> [Int] -> Int
  go count [] _ = count
  go count _ [] = count
  go count (x : xs) (y : ys)
    | x < y = go (count + 1) xs ys
    | otherwise = go count (x : xs) ys

main :: IO ()
main = do
  n <- readLn :: IO Int
  as <- map read . words <$> getLine
  bs <- map read . words <$> getLine
  print (countPairs (take n as) (take n bs))
