import Control.Monad (replicateM)
import Data.List (sort)

inf :: Int
inf = 2 ^ 60

canClear :: [(Int, Int)] -> Int -> Bool
canClear ballons limit = and (zipWith (<=) [0 ..] deadlines)
 where
  deadlines :: [Int]
  deadlines = sort [(limit - h) `div` s | (h, s) <- ballons]

search :: (Int -> Bool) -> Int -> Int -> Int
search ok left right
  | right - left <= 1 = right
  | ok mid = search ok left mid
  | otherwise = search ok mid right
 where
  mid = (left + right) `div` 2

main :: IO ()
main = do
  n <- readLn :: IO Int
  balloons <- replicateM n $ do
    [h, s] <- map read . words <$> getLine
    return (h, s)
  print (search (canClear balloons) 0 inf)
