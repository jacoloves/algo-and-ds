import Control.Monad (replicateM)
import Data.List (foldl')

countPush :: [(Int, Int)] -> Int
countPush pairs = foldl' step 0 (reverse pairs)
 where
  step :: Int -> (Int, Int) -> Int
  step total (a, b) = total + negate (a + total) `mod` b

main :: IO ()
main = do
  n <- readLn :: IO Int
  pairs <- replicateM n $ do
    [a, b] <- map read . words <$> getLine
    return (a, b)
  print (countPush pairs)
