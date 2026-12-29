import Data.Array

subsetSum :: Int -> [Int] -> Bool
subsetSum w0 xs = table ! (n, w0)
 where
  n = length xs

  a :: Array Int Int
  a = listArray (1, n) xs

  table :: Array (Int, Int) Bool
  table = listArray ((0, 0), (n, w0)) [f i w | i <- [0 .. n], w <- [0 .. w0]]

  f 0 w = w == 0
  f i w = table ! (i - 1, w) || (w >= a ! i && table ! (i - 1, w - a ! i))

main :: IO ()
main = do
  (n : w : rest) <- map read . words <$> getContents
  putStrLn (if subsetSum w (take n rest) then "Yes" else "No")
