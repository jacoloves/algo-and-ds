import Control.Monad (foldM, forM_, replicateM)
import Data.Array (Array, accumArray, indices, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Graph (edges)

type Edge = (Int, Int)

type Graph = Array Int [Edge]

type Dist = IOUArray Int Int

inf :: Int
inf = 2 ^ (60 :: Int)

buildGraph :: Int -> [(Int, Int, Int)] -> Graph
buildGraph n edges =
  accumArray (flip (:)) [] (0, n - 1) (reverse [(a, (b, w)) | (a, b, w) <- edges])

chmin :: Dist -> Int -> Int -> IO Bool
chmin dist v x = do
  old <- readArray dist v
  if old > x
    then do
      writeArray dist v x
      return True
    else return False

relaxFrom :: Graph -> Dist -> Bool -> Int -> IO Bool
relaxFrom g dist update v = do
  dv <- readArray dist v
  if dv == inf
    then return update
    else foldM relax update (g ! v)
 where
  relax u (to, w) = do
    dv <- readArray dist v
    changed <- chmin dist to (dv + w)
    return (changed || u)

bellmanFord :: Graph -> Dist -> Int -> Int -> IO Bool
bellmanFord g dist n iter
  | iter >= n = return False
  | otherwise = do
      update <- foldM (relaxFrom g dist) False (indices g)

      if not update
        then return False
        else
          if iter == n - 1
            then return True
            else bellmanFord g dist n (iter + 1)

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

  existNegativeCycle <- bellmanFord g dist n 0

  if existNegativeCycle
    then putStrLn "NEGATIVE CYCLE"
    else forM_ (indices g) $ \v -> do
      d <- readArray dist v
      putStrLn (if d < inf then show d else "INF")
