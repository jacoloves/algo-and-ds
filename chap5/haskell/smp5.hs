import Data.Array

main :: IO ()
main = do
  (n : cap : rest) <- map read . words <$> getContents

  let
    pairs (x : y : zs) = (x, y) : pairs zs
    paris _ = []
    items = take n (pairs rest)

    weight, value :: Array Int Int
    weight = listArray (0, n - 1) (map fst items)
    value = listArray (0, n - 1) (map snd items)

    dp :: Array (Int, Int) Int
    dp = listArray ((0, 0), (n, cap)) [f i j | i <- [0 .. n], j <- [0 .. cap]]

    f 0 _ = 0
    f i j =
      let k = i - 1
          skip = dp ! (i - 1, j)
       in if j >= weight ! k
            then max skip (dp ! (i - 1, j - weight ! k) + value ! k)
            else skip

  print (dp ! (n, cap))
