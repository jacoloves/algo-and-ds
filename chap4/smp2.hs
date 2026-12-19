gcd' :: Int -> Int -> Int
gcd' m 0 = m
gcd' m n = gcd' n (m `mod` n)

main :: IO ()
main = do
  print (gcd' 51 15)
  print (gcd' 15 51)
