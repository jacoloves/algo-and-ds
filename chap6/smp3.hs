import Data.Array
import Data.List (sort)

inf :: Int
inf = 20000000

lowerBound :: Array Int Int -> Int -> Int
lowerBound arr key = go 0 (snd (bounds arr))
 where
  go :: Int -> Int -> Int
  go left right
    | left >= right = left
    | arr ! mid < key = go (mid + 1) right
    | otherwise = go left mid
   where
    mid = left + (right - left) `div` 2

minSum :: [Int] -> [Int] -> Int -> Int
minSum as bs k = minimum (inf : map best as)
 where
  sorted :: Array Int Int
  sorted = listArray (0, length bs) (sort bs ++ [inf])

  best :: Int -> Int
  best a = a + sorted ! lowerBound sorted (k - a)

main :: IO ()
main = do
  [n, k] <- map read . words <$> getLine
  as <- map read . words <$> getLine
  bs <- map read . words <$> getLine
  print (minSum (take n as) (take n bs) k)
