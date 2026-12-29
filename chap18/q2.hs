import Control.Monad (replicateM)
import Data.Array (Array, accumArray, (!))
import Data.List (foldl')

modulus :: Int
modulus = 1000000007

type Graph = Array Int [Int]

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges =
  accumArray (flip (:)) [] (0, n - 1) (concat [[(a, b), (b, a)] | (a, b) <- edges])

dfs :: Graph -> Int -> Int -> (Int, Int)
dfs graph p v = foldl' step (1, 1) [ch | ch <- graph ! v, ch /= p]
 where
  step (notTake, take_) ch =
    let (chNot, chTake) = dfs graph v ch
        notTake' = notTake * ((chNot + chTake) `mod` modulus) `mod` modulus
        take' = take_ * chNot `mod` modulus
     in notTake' `seq` take' `seq` (notTake', take')

getEdge :: IO (Int, Int)
getEdge = do
  [a, b] <- map read . words <$> getLine
  return (a - 1, b - 1)

main :: IO ()
main = do
  n <- readLn
  edges <- replicateM (n - 1) getEdge

  let (notTake, take_) = dfs (buildGraph n edges) (-1) 0

  print ((notTake + take_) `mod` modulus)
