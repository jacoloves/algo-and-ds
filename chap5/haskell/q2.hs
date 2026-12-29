import Data.List (foldl')

subsetSum :: [Int] -> Int -> Bool
subsetSum as w = last final
 where
  initial :: [Bool]
  initial = True : replicate w False

  step :: [Bool] -> Int -> [Bool]
  step row a = zipWith (||) row (replicate (min a (w + 1)) False ++ row)

  final :: [Bool]
  final = foldl' step initial as

main :: IO ()
main = do
  [n, w] <- map read . words <$> getLine
  as <- map read . words <$> getLine
  putStrLn $ if subsetSum (take n as) w then "Yes" else "No"
