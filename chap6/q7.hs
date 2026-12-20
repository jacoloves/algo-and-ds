countAtMost :: [Int] -> Int -> Int
countAtMost pre x = go 0 pre indexed 0
 where
  len :: Int
  len = length pre

  indexed :: [(Int, Int)]
  indexed = zip [0 ..] pre

  go :: Int -> [Int] -> [(Int, Int)] -> Int -> Int
  go _ [] _ total = total
  go i (l : ls) rs total = total' `seq` go (i + 1) ls rs' total'
   where
    rs' = dropWhile (\(_, p) -> p - l <= x) rs
    end = case rs' of
      [] -> len
      (j, _) : _ -> j
    total' = total + (end - i - 1)

search :: (Int -> Bool) -> Int -> Int -> Int
search ok left right
  | right - left <= 1 = right
  | ok mid = search ok left mid
  | otherwise = search ok mid right
 where
  mid = left + (right - left) `div` 2

medianSum :: [Int] -> Int
medianSum as = search enough (-1) (sum as)
 where
  pre = scanl (+) 0 as
  n = length as
  k = n * (n + 1) `div` 2 `div` 2 + 1
  enough x = countAtMost pre x >= k

main :: IO ()
main = do
  n <- readLn :: IO Int
  as <- map read . words <$> getLine
  print (medianSum (take n as))
