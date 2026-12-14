import Data.List (subsequences)

main :: IO ()
main = do
  n : w : rest <- map read . words <$> getContents :: IO [Int]
  let a = take n rest

  let exist = any (\s -> sum s == w) (subsequences a)
  putStrLn (if exist then "Yes" else "No")
