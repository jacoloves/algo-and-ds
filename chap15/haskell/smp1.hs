import Control.Monad (foldM, replicateM)
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.List (sortOn)

data UnionFind = UnionFind
  {par :: IOUArray Int Int, siz :: IOUArray Int Int}

type Edge = (Int, Int, Int)

newUnionFind :: Int -> IO UnionFind
newUnionFind n =
  UnionFind <$> newArray (0, n - 1) (-1) <*> newArray (0, n - 1) 1

root :: UnionFind -> Int -> IO Int
root uf x = do
  p <- readArray (par uf) x
  if p == -1
    then return x
    else do
      r <- root uf p
      writeArray (par uf) x r
      return r

unite :: UnionFind -> Int -> Int -> IO Bool
unite uf x y = do
  rx <- root uf x
  ry <- root uf y
  if rx == ry
    then return False
    else do
      sx <- readArray (siz uf) rx
      sy <- readArray (siz uf) ry
      let (big, small) = if sx < sy then (ry, rx) else (rx, ry)
      writeArray (par uf) small big
      writeArray (siz uf) big (sx + sy)
      return True

kruskal :: UnionFind -> [Edge] -> IO Int
kruskal uf edges = foldM step 0 (sortOn (\(w, _, _) -> w) edges)
 where
  step total (w, u, v) = do
    merged <- unite uf u v
    return (if merged then total + w else total)

getInts :: IO [Int]
getInts = map read . words <$> getLine

getEdge :: IO Edge
getEdge = do
  [u, v, w] <- getInts
  return (w, u, v)

main :: IO ()
main = do
  [n, m] <- getInts
  edges <- replicateM m getEdge

  uf <- newUnionFind n
  kruskal uf edges >>= print
