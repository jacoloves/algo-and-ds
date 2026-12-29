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

    memo :: Array Int Int
    memo = listArray (0, n - 1) (map go [0 .. n - 1])

    go 0 = 0
    go i = foldl' min inf candidates
     where
      candidates =
        [memo ! (i - 1) + abs (h ! i - h ! (i - 1))]
          ++ [memo ! (i - 2) + abs (h ! i - h ! (i - 2)) | i > 1]

  print (memo ! (n - 1))
