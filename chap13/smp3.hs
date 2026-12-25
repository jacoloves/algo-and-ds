import Control.Monad (forM_, replicateM, unless)
import Data.Array (Array, accumArray, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)

type Graph = Array Int [Int]

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges = accumArray (flip (:)) [] (0, n - 1) (reverse edges)

dfs :: Graph -> IOUArray Int Bool -> Int -> IO ()
dfs g seen v = do
  writeArray seen v True
  forM_ (g ! v) $ \nextV -> do
    done <- readArray seen nextV
    unless done $ dfs g seen nextV

getInts :: IO [Int]
getInts = map read . words <$> getLine

getEdge :: IO (Int, Int)
getEdge = do
  [a, b] <- getInts
  return (a, b)

main :: IO ()
main = do
  [n, m, s, t] <- getInts
  edges <- replicateM m getEdge
  seen <- newArray (0, n - 1) False

  dfs (buildGraph n edges) seen s

  reached <- readArray seen t
  putStrLn (if reached then "Yes" else "No")
