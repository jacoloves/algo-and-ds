import Control.Monad (replicateM)
import Data.Array (Array, accumArray, (!))
import Data.List (foldl')

type Graph = Array Int [Int]

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges =
  accumArray
    (flip (:))
    []
    (0, n - 1)
    (concat [[(a, b), (b, a)] | (a, b) <- edges])

dfs :: Graph -> Array Int Int -> Int -> Int -> (Int, Int)
dfs graph weight p v = foldl step (0, weight ! v) children
 where
  children = [ch | ch <- graph ! v, ch /= p]

  step (dp1, dp2) ch =
    let (c1, c2) = dfs graph weight v ch
        new1 = dp1 + max c1 c2
        new2 = dp2 + c1
     in new1 `seq` new2 `seq` (new1, new2)

getInts :: IO [Int]
getInts = map read . words <$> getLine

getEdge :: IO (Int, Int)
getEdge = do
  [a, b] <- getInts
  return (a, b)

main :: IO ()
main = do
  [n] <- getInts
  ws <- getInts
  edges <- replicateM (n - 1) getEdge

  let graph = buildGraph n edges
      weight = accumArray (+) 0 (0, n - 1) (zip [0 ..] ws)
      (r1, r2) = dfs graph weight (-1) 0

  print (max r1 r2)
