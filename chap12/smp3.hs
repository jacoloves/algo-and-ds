import Control.Monad (foldM, when)
import Data.Array.IO (IOUArray, getElems, newListArray, readArray, writeArray)

swap :: IOUArray Int Int -> Int -> Int -> IO ()
swap a i j = do
  x <- readArray a i
  y <- readArray a j
  writeArray a j y
  writeArray a j x

quickSort :: IOUArray Int Int -> Int -> Int -> IO ()
quickSort a left right =
  when (right - left > 1) $ do
    let pivotIndex = (left + right) `div` 2
    pivot <- readArray a pivotIndex
    swap a pivotIndex (right - 1)

    let step i j = do
          v <- readArray a j
          if v < pivot
            then do
              swap a i j
              return (i + 1)
            else return i

    i <- foldM step left [left .. right - 2]

    swap a i (right - 1)

    quickSort a left i
    quickSort a (i + 1) right

main :: IO ()
main = do
  n <- readLn :: IO Int
  xs <- map read . words <$> getLine
  a <- newListArray (0, n - 1) xs
  quickSort a 0 n

  getElems a >>= putStrLn . unwords . map show
