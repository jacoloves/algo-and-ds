import Data.List (elemIndex)

main :: IO ()
main = do
  n : v : rest <- map read . words <$> getContents :: IO [Int]

  let a = take n rest

  let foundId = maybe (-1) id (elemIndex v a)
  print foundId
