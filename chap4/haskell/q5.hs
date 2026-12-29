import Data.Bits ((.|.))

dfs :: Int -> Int -> Int -> Int
dfs k cur mask
  | cur > k = 0
  | otherwise =
      (if mask == 7 then 1 else 0)
        + sum [dfs k (cur * 10 + d) (mask .|. bit) | (d, bit) <- [(7, 4), (5, 2), (3, 1)]]

main :: IO ()
main = do
  k <- readLn
  print (dfs k 0 0)
