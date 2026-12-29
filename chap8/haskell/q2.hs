import Data.IntMap.Strict qualified as IntMap
import Data.List (foldl')

countPairs :: [Int] -> [Int] -> Int
countPairs as bs = foldl' (+) 0 (map lookupCount bs)
 where
  freq :: IntMap.IntMap Int
  freq = IntMap.fromListWith (+) [(a, 1) | a <- as]

  lookupCount :: Int -> Int
  lookupCount b = IntMap.findWithDefault 0 b freq

main :: IO ()
main = do
  [n, m] <- map read . words <$> getLine
  as <- map read . words <$> getLine
  bs <- map read . words <$> getLine
  print (countPairs (take n as) (take m bs))
