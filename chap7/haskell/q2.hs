import Control.Monad (replicateM)
import Data.List (foldl', sort)
import Data.Set qualified as Set

countPairs :: [(Int, Int)] -> [(Int, Int)] -> Int
countPairs reds blues = go 0 Set.empty (zip [0 ..] (sort reds)) (sort blues)
 where
  go :: Int -> Set.Set (Int, Int) -> [(Int, (Int, Int))] -> [(Int, Int)] -> Int
  go count _ _ [] = count
  go count set rs ((bx, by) : bs) =
    case Set.lookupLT (by, minBound) set' of
      Nothing -> go count set' rest bs
      Just r -> go (count + 1) (Set.delete r set') rest bs
   where
    (added, rest) = span (\(_, (rx, _)) -> rx < bx) rs
    set' = foldl' (\s (i, (_, ry)) -> Set.insert (ry, i) s) set added

readPoint :: IO (Int, Int)
readPoint = do
  [x, y] <- map read . words <$> getLine
  return (x, y)

main :: IO ()
main = do
  n <- readLn :: IO Int
  reds <- replicateM n readPoint
  blues <- replicateM n readPoint
  print (countPairs reds blues)
