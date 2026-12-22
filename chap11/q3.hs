import Control.Monad (replicateM_)
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Map.Strict qualified as Map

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

unite :: UnionFind -> (Int, Int) -> IO ()
unite uf (x, y) = do
  rx <- root uf x
  ry <- root uf y
  if rx == ry
    then return ()
    else do
      sx <- readArray (siz uf) rx
      sy <- readArray (siz uf) ry
      let (big, small) = if sx < sy then (ry, rx) else (rx, ry)
      writeArray (par uf) small big
      writeArray (siz uf) big (sx + sy)

getInts :: IO [Int]
getInts = map read . words <$> getLine

getEdge :: IO (Int, Int)
getEdge = do
  [a, b] <- getInts
  return (a - 1, b - 1)

main :: IO ()
main = do
  [n, k, l] <- getInts

  road <- newUnionFind n
  rail <- newUnionFind n

  replicateM_ k (getEdge >>= unite road)
  replicateM_ l (getEdge >>= unite rail)

  keys <- mapM (\i -> (,) <$> root road i <*> root rail i) [0 .. n - 1]

  let count = Map.fromListWith (+) [(key, 1 :: Int) | key <- keys]

  putStrLn (unwords [show (count Map.! key) | key <- keys])
