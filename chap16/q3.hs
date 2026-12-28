import Control.Monad (foldM, replicateM)
import Data.Array (Array, accumArray, (!))
import Data.Array.IO (IOUArray, newArray, newListArray, readArray, writeArray)
import Data.Array.IO.Internals (IOUArray (IOUArray))
import Data.Array.Unboxed (UArray, listArray)
import Data.Array.Unboxed qualified as U
import Data.Bits (xor)
import Data.IntSet qualified as IntSet

inf :: Int
inf = 2 ^ (60 :: Int)

data Network = Network
  { adj :: Array Int [Int]
  , dest :: UArray Int Int
  , cap :: IOUArray Int Int
  }

buildNetwork :: Int -> [(Int, Int, Int)] -> IO Network
buildNetwork n links = do
  let arcs = concatMap (\(u, v, c) -> [(u, v, c), (v, u, 0)]) links
      count = length arcs
      lists =
        accumArray (flip (:)) [] (0, n - 1) [(u, e) | (e, (u, _, _)) <- zip [0 ..] arcs]
      dests = listArray (0, count - 1) [v | (_, v, _) <- arcs]
  caps <- newListArray (0, count - 1) [c | (_, _, c) <- arcs]
  return (Network lists dests caps)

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
        got <- dfs net seen t next (min f c)
        if got > 0
          then do
            writeArray (cap net) e (c - got)
            back <- readArray (cap net) (e `xor` 1)
            writeArray (cap net) (e `xor` 1) (back + got)
            return got
          else try es

macFlow :: Network -> Int -> Int -> Int -> IO ()
macFlow net n s t = do
  seen <- newArray (0, n - 1) False :: IO (IOUArray Int Bool)
  got <- dfs net seen t s inf
  if got == 0
    then return ()
    else macFlow net n s t

reach :: Network -> (Int -> Int) -> Int -> IO IntSet.IntSet
reach net pick start = go IntSet.empty start
 where
  go visited v = foldM step (IntSet.insert v visited) (adj net ! v)

  step visited e = do
    let next = dest net U.! e
    c <- readArray (cap net) (pick e)
    if c > 0 && not (IntSet.member next visited)
      then go visited next
      else return visited

getInts :: IO [Int]
getInts = map read . words <$> getLine

main :: IO ()
main = do
  [n, m, s, t] <- getInts
  edges <- replicateM m $ do
    [u, v, c] <- getInts
    return (u, v, c)

  if s == t
    then print (0 :: Int)
    else do
      net <- buildNetwork n edges
      macFlow net n s t
      sSide <- reach net id s
      tSide <- reach net (`xor` 1) t

      print $
        length
          [ ()
          | (u, v, _) <- edges
          , IntSet.member v sSide
          , IntSet.member v tSide
          ]
