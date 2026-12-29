import Data.Array.Unboxed (UArray, array, elems)
import Data.List (sort)

ranks :: [Int] -> [Int]
ranks xs = elems table
 where
  n = length xs

  sorted = sort (zip xs [0 ..])

  table :: UArray Int Int
  table = array (0, n - 1) [(i, k) | (k, (_, i)) <- zip [0 ..] sorted]

main :: IO ()
main = do
  n <- readLn :: IO Int
  xs <- take n . map read . words <$> getLine
  putStrLn (unwords (map show (ranks xs)))
