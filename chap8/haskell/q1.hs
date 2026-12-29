import Data.IntSet qualified as IntSet

countCommon :: [Int] -> [Int] -> Int
countCommon as bs = length (filter (`IntSet.member` setA) bs)
 where
  setA :: IntSet.IntSet
  setA = IntSet.fromList as

main :: IO ()
main = do
  [n, m] <- map read . words <$> getLine
  as <- map read . words <$> getLine
  bs <- map read . words <$> getLine
  print (countCommon (take n as) (take m bs))
