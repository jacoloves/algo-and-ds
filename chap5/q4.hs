import Data.List (foldl')

inf :: Int
inf = maxBound `div` 2

minCount :: [Int] -> Int -> Int
minCount as w = last final
 where
  initial :: [Int]
  initial = 0 : replicate w inf

  step :: [Int] -> Int -> [Int]
  step row a =
    zipWith min row (replicate (min a (w + 1)) inf ++ map (+ 1) row)

  final :: [Int]
  final = foldl' step initial as

main :: IO ()
main = do
  [n, w, k] <- map read . words <$> getLine
  as <- map read . words <$> getLine
  putStrLn $ if minCount (take n as) w <= k then "Yes" else "No"
