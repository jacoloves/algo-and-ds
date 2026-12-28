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

buildNetwork :: Int -> [(Int, Int)] -> IO Network
buildNetwork n links = do
  let arcs = concatMap (\(u, v) -> [(u, v, 1), (v, u, 0)]) links
      count = length arcs
      lists =
        accumArray (flip (:)) [] (0, n - 1) [(u, e) | (e, (u, _, _)) <- zip [0 ..] arcs]
      dests = listArray (0, count - 1) [v | (_, v, _) <- arcs]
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

main :: IO ()
main = do
  [n, m] <- getInts
  as <- getInts
  bs <- getInts

  let s = n + m
      t = n + m + 1

      fromS = [(s, i) | i <- [0 .. n - 1]]
      toT = [(n + j, t) | j <- [0 .. m - 1]]
      pairs =
        [ (i, n + j)
        | (i, a) <- zip [0 ..] as
        , (j, b) <- zip [0 ..] bs
        , gcd a b > 1
        ]

  net <- buildNetwork (n + m + 2) (fromS ++ toT ++ pairs)
  maxFlow net (n + m + 2) s t >>= print
