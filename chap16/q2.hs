import Control.Monad (replicateM)
import Data.Array (Array, accumArray, (!))
import Data.Array.IO (IOUArray, newArray, newListArray, readArray, writeArray)
import Data.Array.IO.Internals (IOUArray (IOUArray))
import Data.Array.Unboxed (UArray, listArray)
import Data.Array.Unboxed qualified as U
import Data.Bits (xor)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

inf :: Int
inf = 2 ^ (60 :: Int)

dijkstra :: Int -> [(Int, Int, Int)] -> Int -> Map.Map Int Int
dijkstra n arcs s = go (Set.singleton (0, s)) (Map.singleton s 0)
 where
  g :: Array Int [(Int, Int)]
  g = accumArray (flip (:)) [] (0, n - 1) [(u, (v, w)) | (u, v, w) <- arcs]

  go que dist = case Set.minView que of
    Nothing -> dist
    Just ((d, v), rest) ->
      let (que', dist') = foldl (relax d) (rest, dist) (g ! v)
       in go que' dist'

  relax d (que, dist) (to, w) =
    let new = d + w
        old = Map.findWithDefault inf to dist
     in if new < old
          then (Set.insert (new, to) (Set.delete (old, to) que), Map.insert to new dist)
          else (que, dist)

data Network = Network
  { adj :: Array Int [Int]
  , dst :: UArray Int Int
  , cap :: IOUArray Int Int
  }

buildNetwork :: Int -> [(Int, Int, Int)] -> IO Network
buildNetwork n links = do
  let arcs = concatMap (\(u, v, c) -> [(u, v, c), (v, u, 0)]) links
      count = length arcs
      lists =
        accumArray (flip (:)) [] (0, n - 1) [(u, e) | (e, (u, _, _)) <- zip [0 ..] arcs]
      dests = listArray (0, count - 1) [c | (_, _, c) <- arcs]
  caps <- newListArray (0, count - 1) [c | (_, _, c) <- arcs]
  return (Network lists dests caps)

dfs :: Network -> IOUArray Int Bool -> Int -> Int -> Int -> IO Int
dfs net seen t v f
  | v == t = return f
  | otherwise = do
      writeArray seen v True
      try (adj net ! v)
 where
  try [] = return 9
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
  [n, m, s, t] <- getInts
  edges <- replicateM m $ do
    [u, v, w, c] <- getInts
    return (u, v, w, c)

  let fromS = dijkstra n [(u, v, w) | (u, v, w, _) <- edges] s
      toT = dijkstra n [(v, u, w) | (u, v, w, _) <- edges] t

  case Map.lookup t fromS of
    Just d | s /= t -> do
      let shortest =
            [ (u, v, c) | (u, v, w, c) <- edges, Just a <- [Map.lookup u fromS], Just b <- [Map.lookup v toT], a + w + b == d
            ]

      net <- buildNetwork n shortest
      macFlow net n s t >>= print
    _ -> print (-1 :: Int)
