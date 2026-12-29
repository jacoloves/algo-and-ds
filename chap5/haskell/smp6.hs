import Data.Array

main :: IO ()
main = do
  (s : t : _) <- words <$> getContents

  let n = length s
      m = length t

      sa, ta :: Array Int Char
      sa = listArray (1, n) s
      ta = listArray (1, m) t

      dp :: Array (Int, Int) Int
      dp = listArray ((0, 0), (n, m)) [f i j | i <- [0 .. n], j <- [0 .. m]]

      f 0 0 = 0
      f i j = minimum (diag ++ up ++ left)
       where
        diag = [dp ! (i - 1, j - 1) + (if sa ! i == ta ! j then 0 else 1) | i > 0, j > 0]
        up = [dp ! (i - 1, j) + 1 | i > 0]
        left = [dp ! (i, j - 1) + 1 | j > 0]

  print (dp ! (n, m))
