import Control.Monad (replicateM)
import Data.Array (Array, accumArray, (!))
import Data.Array.IO (IOUArray, newArray, newListArray, readArray, writeArray)
import Data.Array.IO.Internals (IOUArray (IOUArray))
import Data.Array.Unboxed (UArray, listArray)
import Data.Array.Unboxed qualified as U
import Data.Bits (xor)

data Network = Network
  { adj :: Array Int [Int]
  , dest :: UArray Int Int
  , cap :: IOUArray Int Int
  }

type Link = (Int, Int, Int, Int)

buildNetwork :: Int -> [Link] -> IO Network
buildNetwork n links = do
  let arcs = concatMap (\(a, b, x, y) -> [(a, b, x), (b, a, y)]) links
      count = length arcs
      lists =
        accumArray
          (flip (:))
          []
          (0, n - 1)
          (reverse [(from, e) | (e, (from, _, _)) <- zip [0 ..] arcs])
      dests = listArray (0, count - 1) [to | (_, to, _) <- arcs]
  caps <- newListArray (0, count - 1) [c | (_, _, c) <- arcs]
  return (Network lists dests caps)

dfs :: Network -> IOUArray Int Bool -> Int -> Int -> IO Bool
dfs net seen t v
  | v == t = return True
  | otherwise = do
      writeArray seen v True
      try (adj net ! v)
 where
  try [] = return False
  try (e : es) = do
    let next = dest net U.! e
    done <- readArray seen next
    c <- readArray (cap net) e

    if done || c == 0
      then try es
      else do
        found <- dfs net seen t next
        if found
          then do
            writeArray (cap net) e (c - 1)
            back <- readArray (cap net) (e `xor` 1)
            writeArray (cap net) (e `xor` 1) (back + 1)
            return True
          else try es

maxFlow :: Network -> Int -> Int -> Int -> IO Int
maxFlow net n s t = loop 0
 where
  loop flow = do
    seen <- newArray (0, n - 1) False :: IO (IOUArray Int Bool)
    found <- dfs net seen t s
    if found
      then loop $! flow + 1
      else return flow

getInts :: IO [Int]
getInts = map read . words <$> getLine

getPair :: IO (Int, Int)
getPair = do
  [a, b] <- getInts
  return (a, b)

main :: IO ()
main = do
  [n, m, e] <- getInts
  targets <- take m <$> getInts
  edges <- replicateM e getPair

  let t = n
      toSink = [(p, t, 1, 0) | p <- targets]
      roads = [(a, b, 1, 1) | (a, b) <- edges]

  net <- buildNetwork (n + 1) (toSink ++ roads)
  maxFlow net (n + 1) 0 t >>= print
