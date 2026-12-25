import Control.Monad (replicateM)
import Data.Array (Array, accumArray, indices, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.List (intercalate)

type Graph = Array Int [Int]

white, gray, black :: Int
white = 0
gray = 1
black = 2

buildGraph :: Int -> [(Int, Int)] -> Graph
buildGraph n edges = accumArray (flip (:)) [] (0, n - 1) (reverse edges)

dfs :: Graph -> IOUArray Int Int -> [Int] -> Int -> IO (Maybe [Int])
dfs g color parents v = do
  writeArray color v gray
  visit (g ! v)
 where
  path = v : parents

  visit [] = do
    writeArray color v black
    return Nothing
  visit (next : others) = do
    c <- readArray color next
    if c == gray
      then return (Just (next : reverse (takeWhile (/= next) path) ++ [next]))
      else
        if c == white
          then do
            result <- dfs g color path next
            case result of
              Just cyc -> return (Just cyc)
              Nothing -> visit others
          else visit others

findCycle :: Graph -> IOUArray Int Int -> [Int] -> IO (Maybe [Int])
findCycle _ _ [] = return Nothing
findCycle g color (v : vs) = do
  c <- readArray color v
  if c /= white
    then findCycle g color vs
    else do
      result <- dfs g color [] v
      case result of
        Just cyc -> return (Just cyc)
        Nothing -> findCycle g color vs

getPair :: IO (Int, Int)
getPair = do
  [a, b] <- map read . words <$> getLine
  return (a, b)

main :: IO ()
main = do
  (n, m) <- getPair
  edges <- replicateM m getPair
  let g = buildGraph n edges

  color <- newArray (0, n - 1) white

  result <- findCycle g color (indices g)
  case result of
    Nothing -> putStrLn "No"
    Just cyc -> do
      putStrLn "Yes"
      putStrLn (intercalate " -> " (map show cyc))
