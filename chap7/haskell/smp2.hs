import Control.Monad (replicateM)
import Data.List (foldl', sortOn)

maxCount :: [(Int, Int)] -> Int
maxCount inter = fst (foldl' step (0, 0) (sortOn snd inter))
 where
  step :: (Int, Int) -> (Int, Int) -> (Int, Int)
  step (res, currentEnd) (s, t)
    | s < currentEnd = (res, currentEnd)
    | otherwise = (res + 1, t)

main :: IO ()
main = do
  n <- readLn :: IO Int
  inter <- replicateM n $ do
    [s, t] <- map read . words <$> getLine
    return (s, t)
  print (maxCount inter)
