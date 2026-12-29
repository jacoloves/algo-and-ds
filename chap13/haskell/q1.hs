import Control.Monad (foldM, forM_, replicateM, unless)
import Data.Array (Array, accumArray, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)

type Graph = Array Int [Int]

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges = accumArray (flip (:)) [] (0, n - 1) (reverse both)
 where
  both = concatMap (\(a, b) -> [(a, b), (b, a)]) edges

dfs :: Graph -> IOUArray Int Bool -> Int -> IO ()
dfs g seen v = do
  writeArray seen v True

  forM_ (g ! v) $ \nextV -> do
    done <- readArray seen nextV
    unless done $ dfs g seen nextV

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

  let step cnt v = do
        done <- readArray seen v
        if done
          then return cnt
          else do
            dfs g seen v
            return (cnt + 1)

  count <- foldM step (0 :: Int) [0 .. n - 1]
  print count
