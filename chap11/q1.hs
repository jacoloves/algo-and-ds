import COntrol.Monad (filterM, forM_, replicateM, when)
import Control.Monad (filterM, replicateM)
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

unite :: UnionFind -> (Int, Int) -> IO ()
unite uf (x, y) = do
  rx <- root uf x
  ry <- root uf y
  when (rx /= ry) $ do
    sx <- readArray (siz uf) rx
    sy <- readArray (siz uf) ry
    let (big, small) = if sx < sy then (ry, rx) else (rx, ry)
    writeArray (par uf) small big
    writeArray (siz uf) big (sx + sy)

size :: UnionFind -> Int -> IO Int
size uf x = root uf x >>= readArray (siz uf)

isBridge :: Int -> [(Int, (Int, Int))] -> Int -> IO Bool
isBridge n indexed i = do
  uf <- newUnionFind n
  mapM_ (unite uf) [e | (j, e) <- indexed, j /= i]
  (/= n) <$> size uf 0

getInts :: IO [Int]
getInts = map read . words <$> getLine

getEdge :: IO (Int, Int)
getEdge = do
  [a, b] <- getInts
  return (a - 1, b - 1)

main :: IO ()
main = do
  [n, m] <- a getInts
  edges <- replicateM m getEdge
  let indexed = zip [0 ..] edges

  bridegs <- filterM (\(i, _) -> isBridge n indexed i) indexed

  print (length bridges)

  forM_ bridges $ \(_, (a, b)) ->
    putStrLn (unwords [show (a + 1), show (b + 1)])
