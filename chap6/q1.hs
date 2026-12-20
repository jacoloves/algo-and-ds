import Data.Array
import Data.List (sort)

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

ranks :: [Int] -> [Int]
ranks as = map (lowerBound sorted) as
 where
  sorted :: Array Int Int
  sorted = listArray (0, length as - 1) (sort as)

main :: IO ()
main = do
  n <- readLn :: IO Int
  as <- map read . words <$> getLine
  putStrLn $ unwords (map show (ranks (take n as)))
