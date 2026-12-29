import Control.Monad (forM_)
import Data.Array.IO (IOUArray, getBounds, getElems, newListArray, readArray, writeArray)

insertionSort :: IOUArray Int Int -> IO ()
insertionSort a = do
  (_, hi) <- getBounds a
  forM_ [1 .. hi] $ \i -> do
    v <- readArray a i
    insert v i
 where
  insert :: Int -> Int -> IO ()
  insert v j
    | j == 0 = writeArray a j v
    | otherwise = do
        left <- readArray a (j - 1)
        if left > v
          then do
            writeArray a j left
            insert v (j - 1)
          else writeArray a j v

main :: IO ()
main = do
  n <- readLn :: IO Int
  xs <- map read . words <$> getLine
  a <- newListArray (0, n - 1) xs
  insertionSort a

  getElems a >>= putStrLn . unwords . map show
