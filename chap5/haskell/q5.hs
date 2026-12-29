import Data.List (foldl')

canMake :: [Int] -> Int -> Bool
canMake as w = last final
 where
  initial :: [Bool]
  initial = True : replicate w False

  step :: [Bool] -> Int -> [Bool]
  step row a = new
   where
    new = zipWith (||) row (replicate (min a (w + 1)) False ++ new)

  final :: [Bool]
  final = foldl' step initial as

main :: IO ()
main = do
  [n, w] <- map read . words <$> getLine
  as <- map read . words <$> getLine
  putStrLn $ if canMake (take n as) w then "Yes" else "No"
