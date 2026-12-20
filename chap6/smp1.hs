import Data.Array

a :: Array Int Int
a = listArray (0, 7) [3, 5, 8, 10, 14, 17, 21, 39]

binarySarch :: Int -> Int
binarySarch key = go 0 (snd (bounds a))
 where
  go :: Int -> Int -> Int
  go left right
    | right < left = -1
    | a ! mid == key = mid
    | a ! mid > key = go left (mid - 1)
    | otherwise = go (mid + 1) right
   where
    mid = left + (right - left) `div` 2

main :: IO ()
main = do
  print (binarySarch 10)
  print (binarySarch 3)
  print (binarySarch 39)

  print (binarySarch (-100))
  print (binarySarch 9)
  print (binarySarch 100)
