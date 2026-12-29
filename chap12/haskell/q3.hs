import Data.Set qualified as Set

kthSmallest :: Int -> [Int] -> [Int]
kthSmallest k = map Set.findMax . drop k . scanl step Set.empty
 where
  step s x
    | Set.size s' > k = Set.deleteMax s'
    | otherwise = s'
   where
    s' = Set.insert x s

main :: IO ()
main = do
  [n, k] <- map read . words <$> getLine
  xs <- take n . map read . words <$> getLine
  mapM_ print (kthSmallest k xs)
