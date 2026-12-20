import Data.Array.Unboxed
import Data.List (sort, tails)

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

maxScore :: [Int] -> Int -> Int
maxScore as m = maximum (0 : candidates)
 where
  pairSums :: [Int]
  pairSums = sort [x + y | rest@(x : _) <- tails as, y <- rest]

  sorted :: UArray Int Int
  sorted = listArray (0, length pairSums - 1) pairSums

  candidates :: [Int]
  candidates =
    [ s + sorted ! (i - 1)
    | s <- pairSums
    , let i = firstIndex sorted (> m - s)
    , i > 0
    ]

main :: IO ()
main = do
  n : m : rest <- map read . words <$> getContents
  print (maxScore (take n rest) m)
