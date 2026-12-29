import Control.Monad (forM_, replicateM, when)
import Data.Array (Array, accumArray, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)

type Graph = Array Int [Int]

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges = accumArray (flip (:)) [] (0,n-1) (reverse both)
  where
    both = concatMap (\(a,b) -> [(a,b), (b,a)]) edges


dfs :: Graph -> IOUArray Int Int -> IOUArray Int Int -> Int -> Int ->Int -> IO () 
dfs g depth size v p d = do
  writeArray depth v d

  let children = filter (/= p) (g!v)

  forM_ children $ \c -> dfs g depth size c v (d+1)

  writeArray size v 1
  forM_ children $ \c -> do
    s <- readArray size v
    sc <- readArray size c
    writeArray size v (s+sc)

getInts :: IO [Int]
getInts = map read . words <$> getLine

getPair :: IO (Int, Int)
getPair = do
  [a,b] <- getInts
  return (a,b)

main :: IO()
main = do
  [n] <- getInts
  edges <- replicateM (n-1) getPair
  let g = buildGraph n edges
      root = 0

  depth <- newArray (0,n-1) 0
  size <- newArray (0,n-1) 0

  when (n>0) $ dfs g depth size root (-1) 0

  forM_ [0..n-1] $ \v->do
    d <- readArray depth v
    s <- readArray size v
    putStrLn (show v ++ ": depth = " ++ show d ++ ", subtree_size = " ++ show s)

