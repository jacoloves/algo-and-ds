import Control.Monad (replicateM)
import Data.Char (digitToInt)

calc :: [Int] -> [Bool] -> Int
calc ds bs = go 0 ds bs
 where
  go cur [d] _ = cur * 10 + d
  go cur (d : ds') (b : bs')
    | b = (cur * 10 + d) + go 0 ds' bs'
    | otherwise = go (cur * 10 + d) ds' bs'
  go _ _ _ = 0

solve :: String -> Int
solve s = sum [calc ds bs | bs <- replicateM (length ds - 1) [False, True]]
 where
  ds = map digitToInt s

main :: IO ()
main = do
  s <- getLine
  print (solve s)
