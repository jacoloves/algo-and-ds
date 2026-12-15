solve :: Int -> Int -> Int
solve k n =
  length
    [ () | x <- [0 .. m], y <- [0 .. m], let z = n - x - y, 0 <= z, z <= k
    ]
 where
  m = min k n

main :: IO ()
main = do
  [k, n] <- map read . words <$> getLine :: IO [Int]
  print (solve k n)
