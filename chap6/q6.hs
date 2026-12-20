import Data.List (foldl')
import Text.Printf (printf)

f :: Double -> Double -> Double -> Double -> Double
f a b c t = a * t + b * sin (c * t * pi)

solve :: Double -> Double -> Double -> Double
solve a b c = snd (foldl' step (0, (100 + b) / a) [1 .. 100 :: Int])
 where
  step :: (Double, Double) -> Int -> (Double, Double)
  step (low, high) _
    | f a b c mid < 100 = (mid, high)
    | otherwise = (low, mid)
   where
    mid = (low + high) / 2

main :: IO ()
main = do
  [a, b, c] <- map read . words <$> getLine
  printf "%.12f\n" (solve a b c)
