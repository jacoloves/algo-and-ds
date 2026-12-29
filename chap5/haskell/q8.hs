import Data.Array
import Text.Printf (printf)

negInf :: Double
negInf = -1e18

maxAvgSum :: [Int] -> Int -> Double
maxAvgSum as m = final ! n
 where
  n = length as

  pre :: Array Int Int
  pre = listArray (0, n) (scanl (+) 0 as)

  avg :: Int -> Int -> Double
  avg j i = fromIntegral (pre ! i - pre ! j) / fromIntegral (i - j)

  initial :: Array Int Double
  initial = listArray (0, n) (0 : replicate n negInf)

  step :: Array Int Double -> Array Int Double
  step prev = listArray (0, n) (negInf : map cell [1 .. n])
   where
    cell i = maximum (negInf : [prev ! j + avg j i | j <- [0 .. i - 1], prev ! j > negInf / 2])

  final :: Array Int Double
  final = iterate step initial !! m

main :: IO ()
main = do
  [n, m] <- map read . words <$> getLine
  as <- map read . words <$> getLine
  printf "%.10f\n" (maxAvgSum (take n as) m)
