solve :: [Int] -> Int
solve = length . takeWhile (all even) . iterate (map (`div` 2))

main :: IO ()
main = do
  _ <- getLine
  as <- map read . words <$> getLine :: IO [Int]
  print (solve as)
