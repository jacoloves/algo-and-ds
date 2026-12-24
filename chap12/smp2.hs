import Control.Monad (forM_, when)
import Data.Array.IO (IOUArray, getElems, newListArray, readArray, writeArray)

merge :: [Int] -> [Int] -> [Int]
merge [] ys = ys
merge xs [] = xs
merge (x : xs) (y : ys)
  | x <= y = x : merge xs (y : ys)
  | otherwise = y : merge (x : xs) ys

mergeSort :: IOUArray Int Int -> Int -> Int -> IO ()
mergeSort a left right =
  when (right - left > 1) $ do
    let mid = left + (right - left) `div` 2

    mergeSort a left mid
    mergeSort a mid right

    ls <- mapM (readArray a) [left .. mid - 1]
    rs <- mapM (readArray a) [mid .. right - 1]

    forM_ (zip [left ..] (merge ls rs)) $ \(i, v) ->
      writeArray a i v

main :: IO ()
main = do
  n <- readLn :: IO Int
  xs <- map read . words <$> getLine
  a <- newListArray (0, n - 1) xs
  mergeSort a 0 n

  getElems a >>= putStrLn . unwords . map show
