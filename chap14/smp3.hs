import Control.Monad (foldM, forM_, replicateM)
import Data.Array (Array, accumArray, indices, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Set (Set)
import Data.Set qualified as Set

type Edge = (Int, Int)

type Graph = Array Int [Edge]

type Dist = IOUArray Int Int

type Queue = Set (Int, Int)

inf :: Int
inf = 2 ^ (60 :: Int)

buildGraph :: Int -> [(Int, Int, Int)] -> Graph
buildGraph n edges =
  accumArray (flip (:)) [] (0, n - 1) (reverse [(a, (b, w)) | (a, b, w) <- edges])

relax :: Dist -> Int -> Queue -> Edge -> IO Queue
relax dist dv que (to, w) = do
  old <- readArray dist to
  let new = dv + w
  if old > new
    then do
      writeArray dist to new
      return (Set.insert (new, to) que)
    else return que

dijkstra :: Graph -> Dist -> Queue -> IO ()
dijkstra g dist que =
  case Set.minView que of
    Nothing -> return ()
    Just ((d, v), rest) -> do
      dv <- readArray dist v
      if d > dv
        then dijkstra g dist rest
        else do
          next <- foldM (relax dist dv) rest (g ! v)
          dijkstra g dist next

getInts :: IO [Int]
getInts = map read . words <$> getLine

getEdge :: IO (Int, Int, Int)
getEdge = do
  [a, b, w] <- getInts
  return (a, b, w)

main :: IO ()
main = do
  [n, m, s] <- getInts
  edges <- replicateM m getEdge
  let g = buildGraph n edges

  dist <- newArray (0, n - 1) inf
  writeArray dist s 0

  dijkstra g dist (Set.singleton (0, s))

  forM_ (indices g) $ \v -> do
    d <- readArray dist v
    putStrLn (if d < inf then show d else "INF")
