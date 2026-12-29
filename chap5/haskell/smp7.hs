import Data.Array

main :: IO ()
main = do
  (n : rest) <- map read . words <$> getContents

  let
    c :: Array (Int, Int) Int
    c = listArray ((0, 0), (n, n)) (take ((n + 1) * (n + 1)) rest)

    dp :: Array Int Int
    dp = listArray (0, n) (map f [0 .. n])

    f 0 = 0
    f i = minimum [dp ! j + c ! (j, i) | j <- [0 .. i - 1]]

  print (dp ! n)
