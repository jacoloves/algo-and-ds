import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Array.ST (STUArray, newArray, readArray, runSTUArray, writeArray)
import Data.Array.Unboxed (UArray, listArray, (!))

inf :: Int
inf = 2 ^ (60 :: Int)

chmin :: STUArray s Int Int -> Int -> Int -> ST s ()
chmin arr i x = do
  cur <- readArray arr i
  when (cur > x) $ writeArray arr i x

dpTable :: Int -> UArray Int Int -> UArray Int Int
dpTable n h = runSTUArray $ do
  dp <- newArray (0, n - 1) inf
  writeArray dp 0 0

  forM_ [0 .. n - 1] $ \i -> do
    cur <- readArray dp i

    when (i + 1 < n) $
      chmin dp (i + 1) (cur + abs (h ! i - h ! (i + 1)))

    when (i + 2 < n) $
      chmin dp (i + 2) (cur + abs (h ! i - h ! (i + 2)))

  return dp

main :: IO ()
main = do
  (n : rest) <- map read . words <$> getContents
  let h = listArray (0, n - 1) (take n rest)
  print (dpTable n h ! (n - 1))
