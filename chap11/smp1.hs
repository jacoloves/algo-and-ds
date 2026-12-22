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

printBool :: Bool -> IO ()
printBool = print . fromEnum

main :: IO ()
main = do
  uf <- newUnionFind 7

  _ <- unite uf 1 2
  _ <- unite uf 2 3
  _ <- unite uf 5 6
  isSame uf 1 3 >>= printBool
  isSame uf 2 5 >>= printBool

  _ <- unite uf 1 6
  isSame uf 2 5 >>= printBool
