import Control.Monad (replicateM)
import Data.Array (Array, accumArray, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)

type Graph = Array Int [Int]

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges = accumArray (flip (:)) [] (0, n - 1) (reverse both)
 where
  both = concatMap (\(a, b) -> [(a, b), (b, a)]) edges

allM :: (a -> IO Bool) -> [a] -> IO Bool
allM _ [] = return True
allM f (x : xs) = do
  ok <- f x
  if ok
    then allM f xs
    else return False

dfs :: Graph -> IOUArray Int Int -> Int -> Int -> IO Bool
dfs g color v cur = do
  writeArray color v cur
  allM visit (g ! v)
 where
  visit nextV = do
    c <- readArray color nextV
    if c == -1
      then dfs g color nextV (1 - cur)
      else return (c /= cur)

getPair :: IO (Int, Int)
getPair = do
  [a, b] <- map read . words <$> getLine
  return (a, b)

main :: IO ()
main = do
  (n, m) <- getPair
  edges <- replicateM m getPair
  let g = buildGraph n edges

  color <- newArray (0, n - 1) (-1)

  let check v = do
        c <- readArray color v
        if c == -1
          then dfs g color v 0
          else return True

  isBipartite <- allM check [0 .. n - 1]
  putStrLn (if isBipartite then "Yes" else "No")
