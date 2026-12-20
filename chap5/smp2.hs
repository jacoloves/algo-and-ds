import Data.Array
import Data.List (foldl')

inf :: Int
inf = 2 ^ (60 :: Int)

main :: IO ()
main = do
  (n : rest) <- map read . words <$> getContents

  let
    h :: Array Int Int
    h = listArray (0, n - 1) (take n rest)

    dp :: Array Int Int
    dp = listArray (0, n - 1) (map f [0 .. n - 1])

    f 0 = 0
    f i = foldl' min inf candidates
     where
      candidates =
        [dp ! (i - 1) + abs (h ! i - h ! (i - 1))]
          ++ [dp ! (i - 2) + abs (h ! i - h ! (i - 2)) | i > 1]

  print (dp ! (n - 1))
