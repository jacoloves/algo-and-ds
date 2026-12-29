import Data.List (foldl')

countSums :: [Int] -> Int -> Int
countSums as w = length (filter id (tail final))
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
  print (countSums (take n as) w)
