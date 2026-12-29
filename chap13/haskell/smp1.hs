import Control.Monad (forM_, replicateM, unless)
import Data.Array (Array, accumArray, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)

type Graph = Array Int [Int]

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges = accumArray (flip (:)) [] (0, n - 1) (reverse edges)

dfs :: Graph -> IOUArray Int Bool -> Int -> IO ()
dfs g seen v = do
  writeArray seen v True
  print v
  forM_ (g ! v) (visit g seen)

visit :: Graph -> IOUArray Int Bool -> Int -> IO ()
visit g seen v = do
  done <- readArray seen v
  unless done $ dfs g seen v

getPair :: IO (Int, Int)
getPair = do
  [a, b] <- map read . words <$> getLine
  return (a, b)

main :: IO ()
main = do
  (n, m) <- getPair
  edges <- replicateM m getPair
  let g = buildGraph n edges
  seen <- newArray (0, n - 1) False

  forM_ [0 .. n - 1] (visit g seen)
