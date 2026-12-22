import Control.Monad (replicateM)
import Data.Array

type Graph = Array Int [Int]

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges = accumArray (flip (:)) [] (0, n - 1) (reverse edges)

main :: IO ()
main = do
  [n, m] <- map read . words <$> getLine

  edges <- replicateM m $ do
    [a, b] <- map read . words <$> getLine
    return (a, b)

  let g = buildGraph n edges

  mapM_ (\(v, ns) -> putStrLn (unwords ((show v ++ ":") : map show ns))) (assocs g)
