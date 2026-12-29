import Control.Monad (filterM, replicateM)
import Data.Array (Array, accumArray, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Sequence (Seq (Empty, (:<|)), (|>))
import Data.Sequence qualified as Seq

type Graph = Array Int [Int]

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges = accumArray (flip (:)) [] (0, n - 1) (reverse edges)

bfs :: Graph -> IOUArray Int Bool -> Seq Int -> IO ()
bfs _ _ Empty = return ()
bfs g seen (v :<| rest) = do
  found <- filterM discover (g ! v)

  bfs g seen (foldl (|>) rest found)
 where
  discover nextV = do
    done <- readArray seen nextV
    if done
      then return False
      else do
        writeArray seen nextV True
        return True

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

  writeArray seen s True
  bfs (buildGraph n edges) seen (Seq.singleton s)

  reached <- readArray seen t
  putStrLn (if reached then "Yes" else "No")
