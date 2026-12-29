import Control.Monad (foldM, replicateM)
import Data.Array (Array, accumArray, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)

type Graph = Array Int [Int]

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges = accumArray (flip (:)) [] (0, n - 1) (reverse edges)

rec :: Graph -> IOUArray Int Bool -> [Int] -> Int -> IO [Int]
rec g seen order v = do
  writeArray seen v True

  order' <- foldM (visit g seen) order (g ! v)

  return (v : order')

visit :: Graph -> IOUArray Int Bool -> [Int] -> Int -> IO [Int]
visit g seen order v = do
  done <- readArray seen v
  if done
    then return order
    else rec g seen order v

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

  order <- foldM (visit g seen) [] [0 .. n - 1]

  putStrLn (concatMap (\v -> show v ++ " -> ") order)
