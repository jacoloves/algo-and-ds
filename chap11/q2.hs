import Control.Monad (foldM, replicateM)
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)

data UnionFind = UnionFind
  {par :: IOUArray Int Int, siz :: IOUArray Int Int}

newUnionFind :: Int -> IO UnionFind
newUnionFind n =
  UnionFind
    <$> newArray (0, n - 1) (-1)
    <*> newArray (0, n - 1) 1

root :: UnionFind -> Int -> IO Int
root uf x = do
  p <- readArray (par uf) x
  if p == -1
    then return x
    else do
      r <- root uf p
      writeArray (par uf) x r
      return r

unite :: UnionFind -> (Int, Int) -> IO Bool
unite uf (x, y) = do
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

restore :: UnionFind -> (Int, [Int]) -> (Int, Int) -> IO (Int, [Int])
restore uf (components, ans) edge = do
  merged <- unite uf edge
  let next = if merged then components - 1 else components
  return (next, components : ans)

getInts :: IO [Int]
getInts = map read . words <$> getLine

getEdge :: IO (Int, Int)
getEdge = do
  [a, b] <- getInts
  return (a - 1, b - 1)

main :: IO ()
main = do
  [n, m] <- getInts
  edges <- replicateM m getEdge
  uf <- newUnionFind n

  (_, ans) <- foldM (restore uf) (n, []) (reverse edges)

  mapM_ print ans
