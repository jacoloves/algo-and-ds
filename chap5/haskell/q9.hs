import Data.Array

minCost :: [Int] -> Int
minCost as = dp ! (0, n)
 where
  n = length as

  pre :: Array Int Int
  pre = listArray (0, n) (scanl (+) 0 as)

  dp :: Array (Int, Int) Int
  dp = array ((0, 0), (n, n)) [((l, r), f l r) | l <- [0 .. n - 1], r <- [l + 1 .. n]]

  f :: Int -> Int -> Int
  f l r
    | r - l == 1 = 0
    | otherwise = minimum [dp ! (l, k) + dp ! (k, r) | k <- [l + 1 .. r - 1]] + pre ! r - pre ! l

main :: IO ()
main = do
  n <- readLn :: IO Int
  as <- map read . words <$> getLine
  print (minCost (take n as))
