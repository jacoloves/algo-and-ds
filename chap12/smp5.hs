import Control.Monad (forM_)
import Data.Array.IO (IOUArray, getElems, newArray, newListArray, readArray, writeArray)
import Data.Array.Unboxed (UArray, accumArray, elems)

maxValue :: Int
maxValue = 100000

bucketSort :: [Int] -> IO [Int]
bucketSort xs = do
  let num :: UArray Int Int
      num = accumArray (+) 0 (0, maxValue - 1) [(x, 1) | x <- xs]

  total <- newListArray (0, maxValue - 1) (scanl1 (+) (elems num)) :: IO (IOUArray Int Int)

  a2 <- newArray (0, length xs - 1) 0 :: IO (IOUArray Int Int)
  forM_ (reverse xs) $ \x -> do
    s <- readArray total x
    let pos = s - 1
    writeArray total x pos
    writeArray a2 pos x

  getElems a2

main :: IO ()
main = do
  n <- readLn :: IO Int
  xs <- take n . map read . words <$> getLine
  sorted <- bucketSort xs

  putStrLn (unwords (map show sorted))
