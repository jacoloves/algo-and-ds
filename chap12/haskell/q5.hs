import Control.Monad (replicateM_)

bound :: Int
bound = 64

phi :: Int -> Int
phi n = go 2 n n
 where
  go p m res
    | p * p > m = if m > 1 then res - res `div` m else res
    | m `mod` p == 0 = go (p + 1) (strip p m) (res - res `div` p)
    | otherwise = go (p + 1) m res

  strip p m
    | m `mod` p == 0 = strip p (m `div` p)
    | otherwise = m

powMod :: Int -> Int -> Int -> Int
powMod _ 0 m = 1 `mod` m
powMod a n m
  | even n = half
  | otherwise = half * (a `mod` m) `mod` m
 where
  h = powMod a (n `div` 2) m
  half = h * h `mod` m

invMod :: Int -> Int -> Int
invMod a0 m = go a0 m 1 0
 where
  go a b u v
    | b == 0 = u `mod` m
    | otherwise = go b (a - t * b) v (u - t * v)
   where
    t = a `div` b

solve :: Int -> Int -> Int
solve _ 1 = bound
solve a m
  | x >= bound = x
  | otherwise = x + l * ((bound - x + l - 1) `div` l)
 where
  p = phi m
  y = solve a p
  r = powMod a y m

  g = gcd m p
  q = p `div` g
  t = (((y - r) `div` g) `mod` q) * invMod ((m `div` g) `mod` q) q `mod` q
  x = r + m * t
  l = m * q

main :: IO ()
main = do
  n <- readLn :: IO Int
  replicateM_ n $ do
    [a, m] <- map read . words <$> getLine
    print (solve a m)
