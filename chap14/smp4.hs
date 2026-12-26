import Control.Monad (forM, forM_, replicateM_)
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)

type Table = IOUArray (Int, Int) Int

inf :: Int
inf = 2 ^ (60 :: Int)

getInts :: IO [Int]
getInts = map read . words <$> getLine

update :: Table -> Int -> Int -> Int -> IO ()
update dp k i j = do
  ij <- readArray dp (i, j)
  ik <- readArray dp (i, k)
  kj <- readArray dp (k, j)
  writeArray dp (i, j) (min ij (ik + kj))

warshallFloyd :: Table -> Int -> IO ()
warshallFloyd dp n =
  forM_ [0 .. n - 1] $ \k ->
    forM_ [0 .. n - 1] $ \i ->
      forM_ [0 .. n - 1] $ \j ->
        update dp k i j

showDist :: Int -> String
showDist d
  | d < inf `div` 2 = show d
  | otherwise = "INF"

main :: IO ()
main = do
  [n, m] <- getInts
  dp <- newArray ((0, 0), (n - 1, n - 1)) inf :: IO Table

  replicateM_ m $ do
    [a, b, w] <- getInts
    writeArray dp (a, b) w

  forM_ [0 .. n - 1] $ \v -> writeArray dp (v, v) 0

  warshallFloyd dp n

  diagonal <- forM [0 .. n - 1] $ \v -> readArray dp (v, v)

  if any (< 0) diagonal
    then putStrLn "NEGATIVE CYCLE"
    else forM_ [0 .. n - 1] $ \i -> do
      row <- forM [0 .. n - 1] $ \j -> readArray dp (i, j)
      putStrLn (unwords (map showDist row))
