import Control.Monad (replicateM)
import Data.List (sortOn)

canFinish :: [(Int, Int)] -> Bool
canFinish jobs = and (zipWith (<=) finishTimes deadlines)
 where
  sorted :: [(Int, Int)]
  sorted = sortOn snd jobs

  finishTimes :: [Int]
  finishTimes = scanl1 (+) (map fst sorted)

  deadlines :: [Int]
  deadlines = map snd sorted

main :: IO ()
main = do
  n <- readLn :: IO Int
  jobs <- replicateM n $ do
    [d, t] <- map read . words <$> getLine
    return (d, t)
  putStrLn $ if canFinish jobs then "Yes" else "No"
