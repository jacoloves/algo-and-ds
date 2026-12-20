import Data.List (foldl')

canMake :: [Int] -> [Int] -> Int -> Bool
canMake as ms w = last final >= 0
 where
  initial :: [Int]
  initial = 0 : replicate w (-1)

  step :: [Int] -> (Int, Int) -> [Int]
  step row (a, m) = new
   where
    new = zipWith pick row (replicate (min a (w + 1)) (-1) ++ new)
    pick r s
      | r >= 0 = m
      | s > 0 = s - 1
      | otherwise = -1

  final :: [Int]
  final = foldl' step initial (zip as ms)

main :: IO ()
main = do
  [n, w] <- map read . words <$> getLine
  as <- map read . words <$> getLine
  ms <- map read . words <$> getLine
  putStrLn $ if canMake (take n as) (take n ms) w then "Yes" else "No"
