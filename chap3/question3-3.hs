import Data.List (foldl')

step :: (Int, Int) -> Int -> (Int, Int)
step (m1, m2) x
  | x < m1 = (x, m1)
  | x < m2 = (m1, x)
  | otherwise = (m1, m2)

main :: IO ()
main = do
  n : rest <- map read . words <$> getContents :: IO [Int]
  x : v : zd <- return (take n rest)
  let (_, second) = foldl' step (min x y, max x y) zs
  print second
