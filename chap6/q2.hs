import Data.Array
import Data.List (sort)

firstIndex :: Array Int Int -> (Int -> Bool) -> Int
firstIndex arr ok = go 0 (snd (bounds arr) + 1)
 where
  go :: Int -> Int -> Int
  go left right
    | left >= right = left
    | ok (arr ! mid) = go left mid
    | otherwise = go (mid + 1) right
   where
    mid = left + (right - left) `div` 2

countTriples :: [Int] -> [Int] -> [Int] -> Int
countTriples as bs cs = sum (map count bs)
 where
  toSorted :: [Int] -> Array Int Int
  toSorted xs = listArray (0, length xs - 1) (sort xs)

  sa = toSorted as
  sc = toSorted cs
  n = length cs

  count :: Int -> Int
  count b = firstIndex sa (>= b) * (n - firstIndex sc (> b))

main :: IO ()
main = do
  n <- readLn :: IO Int
  as <- map read . words <$> getLine
  bs <- map read . words <$> getLine
  cs <- map read . words <$> getLine
  print (countTriples (take n as) (take n bs) (take n cs))
