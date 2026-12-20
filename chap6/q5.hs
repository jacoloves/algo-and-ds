import Data.Array.Unboxed
import Data.List (sort)

firstIndex :: UArray Int Int -> (Int -> Bool) -> Int
firstIndex arr ok = go 0 (snd (bounds arr) + 1)
 where
  go :: Int -> Int -> Int
  go left right
    | left >= right = left
    | ok (arr ! mid) = go left mid
    | otherwise = go (mid + 1) right
   where
    mid = left + (right - left) `div` 2

search :: (Int -> Bool) -> Int -> Int -> Int
search ok left right
  | right - left <= 1 = right
  | ok mid = search ok left mid
  | otherwise = search ok mid right
 where
  mid = left + (right - left) `div` 2

kthProduct :: [Int] -> [Int] -> Int -> Int
kthProduct as bs k = search enough 0 (maximum as * maximum bs)
 where
  sb :: UArray Int Int
  sb = listArray (0, length bs - 1) (sort bs)

  enough :: Int -> Bool
  enough x = sum [firstIndex sb (> x `div` a) | a <- as] >= k

main :: IO ()
main = do
  n : k : rest <- map read . words <$> getContents
  let (as, others) = splitAt n rest
  print (kthProduct as (take n others) k)
