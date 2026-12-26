import Control.Monad (forM_, replicateM, replicateM_, when)
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)

type Edge = (Int, Int, Int)

type Dist = IOUArray Int Int

type Flags = IOUArray Int Bool

negInf :: Int
negInf = -(2 ^ (60 :: Int))

relax :: Dist -> Edge -> IO ()
relax dist (a, b, w) = do
  da <- readArray dist a
  when (da /= negInf) $ do
    db <- readArray dist b
    writeArray dist b (max db (da + w))

mark :: Dist -> Flags -> Edge -> IO ()
mark dist unbounded (a, b, w) = do
  da <- readArray dist a
  when (da /= negInf) $ do
    db <- readArray dist b
    ua <- readArray unbounded a
    when (ua || da + w > db) $ writeArray unbounded b True

getInts :: IO [Int]
getInts = map read . words <$> getLine

getEdge :: IO Edge
getEdge = do
  [a, b, w] <- getInts
  return (a, b, w)

main :: IO ()
main = do
  [n, m] <- getInts
  edges <- replicateM m getEdge

  dist <- newArray (0, n - 1) negInf :: IO Dist
  writeArray dist 0 0

  replicateM_ (n - 1) $ forM_ edges (relax dist)

  unbounded <- newArray (0, n - 1) False :: IO Flags
  replicateM_ n $ forM_ edges (mark dist unbounded)

  goalUnbounded <- readArray unbounded (n - 1)
  if goalUnbounded
    then putStrLn "inf"
    else readArray dist (n - 1) >>= print
