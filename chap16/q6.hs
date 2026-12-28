import Data.Array (Array, accumArray, (!))
import Data.Array.IO (IOUArray, newArray, newListArray, readArray, writeArray)
import Data.Array.IO.Internals (IOUArray (IOUArray))
import Data.Array.Unboxed (UArray, listArray)
import Data.Array.Unboxed qualified as U
import Data.Bits (xor)

inf :: Int
inf = 2 ^ (60 :: Int)

data Network = Network
  { adj :: Array Int [Int]
  , dest :: UArray Int Int
  , cap :: IOUArray Int Int
  }

buildNerwork :: Int -> [(Int, Int, Int)] -> IO Network
buildNerwork n links = do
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
          else try es

macFlow :: Network -> Int -> Int -> Int -> IO Int
macFlow net n s t = loop 0
 where
  loop flow = do
    seen <- newArray (0, n - 1) False :: IO (IOUArray Int Bool)
    got <- dfs net seen t s inf
    if got == 0
      then return flow
      else loop $! flow + got

getInts :: IO [Int]
getInts = map read . words <$> getLine

main :: IO ()
main = do
  [n] <- getInts
  values <- getInts

  let s = 0
      t = n + 1
      gems = zip [1 ..] values
      positive = [(i, t, a) | (i, a) <- gems, a > 0]
      negative = [(s, i, -a) | (i, a) <- gems, a <= 0]
      multiples = [(i, j, inf) | i <- [1 .. n], j <- [2 * i, 3 * i .. n]]

  net <- buildNerwork (n + 2) (positive ++ negative ++ multiples)
  flow <- macFlow net (n + 2) s t

  print (sum (filter (> 0) values) - flow)
