import Data.List (foldl')

step :: (Int, Int, Int) -> (Int, Int, Int) -> (Int, Int, Int)
step (p, q, r) (a, b, c) =
  let x = max q r + a
      y = max p r + b
      z = max p q + c
   in x `seq` y `seq` z `seq` (x, y, z)

triples :: [Int] -> [(Int, Int, Int)]
triples (a : b : c : rest) = (a, b, c) : triples rest
triples _ = []

main :: IO ()
main = do
  (n : rest) <- map read . words <$> getContents
  let days = take n (triples rest)
      (p, q, r) = foldl' step (0, 0, 0) days
  print (maximum [p, q, r])
