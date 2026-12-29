import Control.Monad (foldM, forM_, replicateM)
import Data.Array (Array, accumArray, bounds, (!))
import Data.Array.IO (IOUArray, getElems, newArray, readArray, writeArray)
import Data.Sequence (Seq (..), (|>))
import Data.Sequence qualified as Seq

type Graph = Array Int [Int]

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges = accumArray (flip (:)) [] (0, n - 1) (reverse both)
 where
  both = concatMap (\(a, b) -> [(a, b), (b, a)]) edges

bfs :: Graph -> Int -> IO [Int]
bfs g s = do
  dist <- newArray (bounds g) (-1) :: IO (IOUArray Int Int)
  writeArray dist s 0
  loop dist (Seq.singleton s)
  getElems dist
 where
  loop :: IOUArray Int Int -> Seq Int -> IO ()
  loop _ Empty = return ()
  loop dist (v :<| rest) = do
    d <- readArray dist v

    let push que x = do
          dx <- readArray dist x
          if dx /= -1
            then return que
            else do
              writeArray dist x (d + 1)
              return (que |> x)

    que' <- foldM push rest (g ! v)
    loop dist que'

getPair :: IO (Int, Int)
getPair = do
  [a, b] <- map read . words <$> getLine
  return (a, b)

main :: IO ()
main = do
  (n, m) <- getPair
  edges <- replicateM m getPair
  dist <- bfs (buildGraph n edges) 0

  forM_ (zip [0 :: Int ..] dist) $ \(v, d) ->
    putStrLn (show v ++ ": " ++ show d)
