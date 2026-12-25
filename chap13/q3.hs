import Control.Monad (replicateM)
import Data.Array (Array, accumArray, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Sequence (Seq (Empty, (:<|)), (|>))
import Data.Sequence qualified as Seq

type Graph = Array Int [Int]

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges = accumArray (flip (:)) [] (0, n - 1) (reverse both)
 where
  both = concatMap (\(a, b) -> [(a, b), (b, a)]) edges

bfs :: Graph -> IOUArray Int Int -> Seq Int -> IO Bool
bfs _ _ Empty = return True
bfs g color (v :<| rest) = do
  cur <- readArray color v
  visit cur rest (g ! v)
 where
  visit _ que [] = bfs g color que
  visit cur que (nextV : others) = do
    c <- readArray color nextV
    if c == -1
      then do
        writeArray color nextV (1 - cur)
        visit cur (que |> nextV) others
      else
        if c == cur
          then return False
          else visit cur que others

checkAll :: Graph -> IOUArray Int Int -> [Int] -> IO Bool
checkAll _ _ [] = return True
checkAll g color (v : vs) = do
  c <- readArray color v
  if c /= -1
    then checkAll g color vs
    else do
      writeArray color v 0
      ok <- bfs g color (Seq.singleton v)
      if ok
        then checkAll g color vs
        else return False

getPair :: IO (Int, Int)
getPair = do
  [a, b] <- map read . words <$> getLine
  return (a, b)

main :: IO ()
main = do
  (n, m) <- getPair
  edges <- replicateM m getPair

  color <- newArray (0, n - 1) (-1)

  isBipartite <- checkAll (buildGraph n edges) color [0 .. n - 1]
  putStrLn (if isBipartite then "Yes" else "No")
