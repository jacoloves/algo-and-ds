import Control.Monad (foldM_, forM_, when)
import Data.Array.IO (IOUArray, getBounds, getElems, newListArray, readArray, writeArray)

swap :: IOUArray Int Int -> Int -> Int -> IO ()
swap a i j = do
  x <- readArray a i
  y <- readArray a j
  writeArray a i y

heapify :: IOUArray Int Int -> Int -> Int -> IO ()
heapify a i n = do
  let child1 = i * 2 + 1
      child2 = child1 + 1
  when (child1 < n) $ do
    child <-
      if child2 < n
        then do
          v1 <- readArray a child1
          v2 <- readArray a child2
          return (if v2 > v1 then child2 else child1)
        else return child1

    parentValue <- readArray a i
    childValue <- readArray a child
    when (childValue > parentValue) $ do
      swap a i child
      heapify a child n

heapSort :: IOUArray Int Int -> IO ()
heapSort a = do
  (_, hi) <- getBounds a
  let n = hi + 1

  forM_ [n `div` 2 - 1, n `div` 2 - 2 .. 0] $ \i -> heapify a i n

  forM_ [n - 1, n - 2 .. 1] $ \i -> do
    swap a 0 i
    heapify a 0 i

main :: IO ()
main = do
  n <- readLn :: IO Int
  xs <- map read . words <$> getLine
  a <- newListArray (0, n - 1) xs
  heapSort a

  getElems a >>= putStrLn . unwords . map show
