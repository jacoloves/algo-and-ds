import Data.List (foldl')

inf :: Int
inf = 2000000

main :: IO ()
main = do
  n : rest <- map read . words <$> getContents :: IO [Int]
  let a = take n rest
  let minValue = foldl' min inf a
  print minValue
