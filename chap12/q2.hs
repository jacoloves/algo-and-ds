import Control.Monad (replicateM)
import Data.List (sort)

minCost :: Int -> [(Int, Int)] -> Int
minCost _ [] = 0
minCost m ((a, b) : rest)
  | m == 0 = 0
  | otherwise = a * buy + minCost (m - buy) rest
 where
  buy = min b m

getPair :: IO (Int, Int)
getPair = do
  [x, y] <- map read . words <$> getLine
  return (x, y)

main :: IO ()
main = do
  (n, m) <- getPair
  shops <- replicateM n getPair

  print (minCost m (sort shops))
