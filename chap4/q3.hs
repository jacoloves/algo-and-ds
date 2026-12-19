fibClosed :: Int -> Int
fibClosed n = round ((phi ^ n - psi ^ n) / s5)
 where
  s5 = sqrt 5 :: Double
  phi = (1 + s5) / 2
  psi = (1 - s5) / 2

fibs :: [Int]
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

main :: IO ()
main = do
  let maxN = 70
      bad = [n | n <- [0 .. maxN], fibClosed n /= fibs !! n]
  putStrLn ("不一致の項: " ++ show bad)
