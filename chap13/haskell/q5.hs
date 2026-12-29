import Control.Monad (filterM, forM_, replicateM)
import Data.Array (Array, accumArray, bounds, elems, indices, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Sequence (Seq (Empty, (:<|)), (|>))
import Data.Sequence qualified as Seq

type Graph = Array Int [Int]

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges = accumArray (flip (:)) [] (0, n - 1) (reverse edges)

bfs :: Graph -> IOUArray Int Int -> Seq Int -> [Int] -> IO [Int]
bfs _ _ Empty acc = return (reverse acc)
bfs g indeg (v :<| rest) acc = do
  ready <- filterM remove (g ! v)

  bfs g indeg (foldl (|>) rest ready) (v : acc)
 where
  remove next = do
    d <- readArray indeg next
    writeArray indeg next (d - 1)
    return (d - 1 == 0)

topologicalSort :: Graph -> IO [Int]
topologicalSort g = do
  indeg <- newArray (bounds g) 0 :: IO (IOUArray Int Int)

  forM_ (concat (elems g)) $ \next -> do
    d <- readArray indeg next
    writeArray indeg next (d + 1)

  starts <- filterM (\v -> (== 0) <$> readArray indeg v) (indices g)

  bfs g indeg (Seq.fromList starts) []

getPair :: IO (Int, Int)
getPair = do
  [a, b] <- map read . words <$> getLine
  return (a, b)

main :: IO ()
main = do
  (n, m) <- getPair
  edges <- replicateM m getPair

  order <- topologicalSort (buildGraph n edges)

  putStrLn $
    if length order < n
      then "cycle"
      else concatMap (\v -> show v ++ " -> ") order
