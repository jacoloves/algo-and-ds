import Data.Array

lcs :: String -> String -> String
lcs s t = reverse (walk n m)
 where
  n = length s
  m = length t

  sa :: Array Int Char
  sa = listArray (1, n) s

  ta :: Array Int Char
  ta = listArray (1, m) t

  dp :: Array (Int, Int) Int
  dp = array ((0, 0), (n, m)) [((i, j), f i j) | i <- [0 .. n], j <- [0 .. m]]

  f :: Int -> Int -> Int
  f 0 _ = 0
  f _ 0 = 0
  f i j
    | sa ! i == ta ! j = dp ! (i - 1, j - 1) + 1
    | otherwise = max (dp ! (i - 1, j)) (dp ! (i, j - 1))

  walk :: Int -> Int -> String
  walk 0 _ = []
  walk _ 0 = []
  walk i j
    | sa ! i == ta ! j = sa ! j : walk (i - 1) (j - 1)
    | dp ! (i - 1, j) >= dp ! (i, j - 1) = walk (i - 1) j
    | otherwise = walk i (j - 1)

main :: IO ()
main = do
  s <- getLine
  t <- getLine
  putStrLn (lcs s t)
