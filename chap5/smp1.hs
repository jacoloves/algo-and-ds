import Data.Array

main :: IO ()
main = do
  (n : rest) <- map read . words <$> getContents

  let h :: Array Int Int
      h = listArray (0, n - 1) (take n rest)

      dp :: Array Int Int
      dp = listArray (0, n - 1) (map f [0 .. n - 1])

      f 0 = 0
      f 1 = abs (h ! 1 - h ! 0)
      f i =
        min
          (dp ! (i - 1) + abs (h ! i - h ! (i - 1)))
          (dp ! (i - 2) + abs (h ! i - h ! (i - 2)))

  print (dp ! (n - 1))
