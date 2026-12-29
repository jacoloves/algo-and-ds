import Control.Monad (foldM, forM_, replicateM)
import Data.Array (Array, accumArray, indices, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)

type Edge = (Int, Int)

type Graph = Array Int [Edge]

type Dist = IOUArray Int Int

type Used = IOUArray Int Bool

inf :: Int
inf = 2 ^ (60 :: Int)

buildGraph :: Int -> [(Int, Int, Int)] -> Graph
buildGraph n edges =
  accumArray (flip (:)) [] (0, n - 1) (reverse [(a, (b, w)) | (a, b, w) <- edges])

chmin :: Dist -> Int -> Int -> IO ()
chmin dist v x = do
  old <- readArray dist v
  if old > x
    then writeArray dist v x
    else return ()

selectMin :: Graph -> Dist -> Used -> IO Int
selectMin g dist used = do
  (_, minV) <- foldM step (inf, -1) (indices g)
  return minV
 where
  step (minDist, minV) v = do
    u <- readArray used v
    d <- readArray dist v
    if not u && d < minDist
      then return (d, v)
      else return (minDist, minV)

dijkstra :: Graph -> Dist -> Used -> IO ()
dijkstra g dist used = do
  v <- selectMin g dist used

  if v == -1
    then return ()
    else do
      dv <- readArray dist v

      forM_ (g ! v) $ \(to, w) -> chmin dist to (dv + w)

      writeArray used v True
      dijkstra g dist used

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

  used <- newArray (0, n - 1) False
  dist <- newArray (0, n - 1) inf
  writeArray dist s 0

  dijkstra g dist used

  forM_ (indices g) $ \v -> do
    d <- readArray dist v
    putStrLn (if d < inf then show d else "INF")
