import Control.Monad (replicateM)
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)

data UnionFind = UnionFind
  { par :: IOUArray Int Int
  , siz :: IOUArray Int Int
  , diff :: IOUArray Int Int
  }

newUnionFind :: Int -> IO UnionFind
newUnionFind n =
  UnionFind
    <$> newArray (0, n - 1) (-1)
    <*> newArray (0, n - 1) 1
    <*> newArray (0, n - 1) 0

root :: UnionFind -> Int -> IO (Int, Int)
root uf x = do
  p <- readArray (par uf) x
  if p == -1
    then return (x, 0)
    else do
      (r, wp) <- root uf p
      dx <- readArray (diff uf) x
      let wx = dx + wp
      writeArray (par uf) x r
      writeArray (diff uf) x wx
      return (r, wx)

unite :: UnionFind -> (Int, Int, Int) -> IO Bool
unite uf (x, y, d) = do
  (rx, wx) <- root uf x
  (ry, wy) <- root uf y
  if rx == ry
    then return (wy - wx == d)
    else do
      sx <- readArray (siz uf) rx
      sy <- readArray (siz uf) ry
      let w = d + wx - wy
          (big, small, ws)
            | sx < sy = (ry, rx, -w)
            | otherwise = (rx, ry, w)
      writeArray (par uf) small big
      writeArray (diff uf) small ws
      writeArray (siz uf) big (sx + sy)
      return True

getInts :: IO [Int]
getInts = map read . words <$> getLine

getCond :: IO (Int, Int, Int)
getCond = do
  [l, r, d] <- getInts
  return (l - 1, r - 1, d)

main :: IO ()
main = do
  [n, m] <- getInts
  conds <- replicateM m getCond
  uf <- newUnionFind n

  results <- mapM (unite uf) conds

  putStrLn (if and results then "Yes" else "No")
