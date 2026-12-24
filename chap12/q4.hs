import Data.List (sort)

chunksOf5 :: [Int] -> [[Int]]
chunksOf5 [] = []
chunksOf5 xs = g : chunksOf5 rest
 where
  (g, rest) = splitAt 5 xs

select :: Int -> [Int] -> Int
select k xs
  | n <= 5 = sort xs !! k
  | k < l = select k less
  | k < l + e = pivot
  | otherwise = select (k - l - e) greater
 where
  n = length xs

  medians = map median (chunksOf5 xs)
  median g = sort g !! (length g `div` 2)

  pivot = select (length medians `div` 2) medians

  less = filter (< pivot) xs
  greater = filter (> pivot) xs
  l = length less
  e = length (filter (== pivot) xs)

main :: IO ()
maind = do
  [n, k] <- map read . words <$> getLine
  xs <- take n . map read . words <$> getLine
  print (select (k - 1) xs)
