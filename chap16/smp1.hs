import Control.Monad (replicateM)
import Data.Array (Array, accumArray, (!))
import Data.Array.IO (IOUArray, newArray, newListArray, readArray, writeArray)
import Data.Array.IO.Internals (IOUArray (IOUArray))
import Data.Array.Unboxed (UArray, listArray)
import Data.Array.Unboxed qualified as U
import Data.Bits (xor)

data Network = Network
  {adj :: Array Int [Int], dest :: UArray Int Int, cap :: IOUArray Int Int}

inf :: Int
inf = 2 ^ (60 :: Int)

buildNetwork :: Int -> [(Int, Int, Int)] -> IO Network
buildNetwork n edges = do
  let count = 2 * length edges
      arcs = concatMap (\(u, v, c) -> [(u, v, c), (v, u, 0)]) edges
      lists =
        accumArray
          (flip (:))
          []
          (0, n - 1)
          (reverse [(from, e) | (e, (from, _, _)) <- zip [0 ..] arcs])
      dests = listArray (0, count - 1) [to | (_, to, _) <- arcs]
  caps <- newListArray (0, count - 1) [c | (_, _, c) <- arcs]
  return (Network lists dests caps)

runFlow :: Network -> Int -> Int -> IO ()
runFlow net e f = do
  forward <- readArray (cap net) e
  writeArray (cap net) e (forward - f)
  backward <- readArray (cap net) (e `xor` 1)
  writeArray (cap net) (e `xor` 1) (backward + f)

dfs :: Network -> IOUArray Int Bool -> Int -> Int -> Int -> IO Int
dfs net seen t v f
  | v == t = return f
  | otherwise = do
      writeArray seen v True
      try (adj net ! v)
 where
  try [] = return 0
  try (e : es) = do
    let next = dest net U.! e
    done <- readArray seen next
    c <- readArray (cap net) e

    if done || c == 0
      then try es
      else do
        flow <- dfs net seen t next (min f c)
        if flow == 0
          then try es
          else do
            runFlow net e flow
            return flow

maxFlow :: Network -> Int -> Int -> Int -> IO Int
maxFlow net n s t = loop 0
 where
  loop res = do
    seen <- newArray (0, n - 1) False :: IO (IOUArray Int Bool)
    flow <- dfs net seen t s inf

    if flow == 0
      then return res
      else loop $! res + flow

getInts :: IO [Int]
getInts = map read . words <$> getLine

getEdge :: IO (Int, Int, Int)
getEdge = do
  [u, v, c] <- getInts
  return (u, v, c)

main :: IO ()
main = do
  [n, m] <- getInts
  edges <- replicateM m getEdge
  net <- buildNetwork n edges

  maxFlow net n 0 (n - 1) >>= print
