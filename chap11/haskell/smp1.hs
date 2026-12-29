import Control.Monad (filterM, replicateM_)
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)

data UnionFind = UnionFind
  { par :: IOUArray Int Int
  , siz :: IOUArray Int Int
  }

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

isSame :: UnionFind -> Int -> Int -> IO Bool
isSame uf x y = (==) <$> root uf x <*> root uf y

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

size :: UnionFind -> Int -> IO Int
size uf x = root uf x >>= readArray (siz uf)

getInts :: IO [Int]
getInts = map read . words <$> getLine

main :: IO ()
main = do
  [n, m] <- getInts
  uf <- newUnionFind n

  replicateM_ m $ do
    [a, b] <- getInts
    _ <- unite uf a b
    return ()

  roots <- filterM (\x -> (== x) <$> root uf x) [0 .. n - 1]
  print (length roots)
