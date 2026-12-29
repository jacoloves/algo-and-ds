import Control.Monad (replicateM)
import Data.Array (Array, accumArray, (!))
import Data.Graph (edges)
import Data.List (foldl')

type Graph = Array Int [Int]

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges =
  accumArray (flip (:)) [] (0, n - 1) (concat [[(a, b), (b, a)] | (a, b) <- edges])

dfs :: Graph -> Int -> Int -> (Bool, Int)
dfs graph p v
  | childChosen = (False, total)
  | otherwise = (True, total + 1)
 where
  (childChosen, total) = foldl' step (False, 0) [ch | ch <- graph ! v, ch /= p]

  step (chosen, count) ch =
    let (c, k) = dfs graph v ch
        chosen' = chosen || c
        count' = count + k
     in chosen `seq` count' `seq` (chosen', count')

getEdge :: IO (Int, Int)
getEdge = do
  [a, b] <- map read . words <$> getLine
  return (a, b)

main :: IO ()
main = do
  n <- readLn
  edges <- replicateM (n - 1) getEdge

  print (snd (dfs (buildGraph n edges) (-1) 0))
