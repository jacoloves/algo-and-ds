import Control.Monad (replicateM)
import Data.Array

data Edge = Edge
  {edgeTo :: Int, edgeWeight :: Int}

type Graph = Array Int [Edge]

buildGraph :: Int -> [(Int, Edge)] -> Graph
buildGraph n edges = accumArray (flip (:)) [] (0, n - 1) (reverse edges)

main :: IO ()
main = do
  [n, m] <- map read . words <$> getLine

  edges <- replicateM m $ do
    [a, b, w] <- map read . words <$> getLine
    return (a, Edge b w)

  let g = buildGraph n edges

  mapM_ (\(v, es) -> putStrLn (unwords ((show v ++ ":") : map showEdge es))) (assocs g)
 where
  showEdge :: Edge -> String
  showEdge e = show (edgeTo e) ++ "(" ++ show (edgeWeight e) ++ ")"
