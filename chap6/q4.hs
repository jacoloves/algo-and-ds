import Data.List (foldl')

canPlace :: [Int] -> Int -> Int -> Bool
canPlace [] _ _ = False
canPlace (x : xs) m d = count >= m
 where
  step :: (Int, Int) -> Int -> (Int, Int)
  step (c, lastPos) pos
    | pos - lastPos >= d = (c + 1, pos)
    | otherwise = (c, lastPos)

  (count, _) = foldl' step (1, x) xs

search :: (Int -> Bool) -> Int -> Int -> Int
search ok left right
  | right - left <= 1 = left
  | ok mid = search ok mid right
  | otherwise = search ok left mid
 where
  mid = left + (right - left) `div` 2

main :: IO ()
main = do
  n : m : rest <- map read . words <$> getContents
  let as = take n rest
  print (search (canPlace as m) 0 (last as + 1))
