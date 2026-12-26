import Control.Monad (filterM, forM_)
import Data.Array (Array, accumArray, bounds, elems, indices, (!))
import Data.Array.IO (IOUArray, getElems, newArray, readArray, writeArray)
import Data.ByteString.Char8 qualified as BS
import Data.Maybe (mapMaybe)

type Graph = Array Int [Int]

type IntArray = IOUArray Int Int

solve :: Graph -> IntArray -> IntArray -> [Int] -> IO ()
solve _ _ _ [] = return ()
solve g indeg dp (v : rest) = do
  dv <- readArray dp v

  ready <- filterM (relax dv) (g ! v)

  solve g indeg dp (ready ++ rest)
 where
  relax dv next = do
    old <- readArray dp next
    writeArray dp next (max old (dv + 1))

    d <- readArray indeg next
    writeArray indeg next (d - 1)
    return (d == 1)

getInts :: IO [Int]
getInts = map fst . mapMaybe BS.readInt . BS.words <$> BS.getLine

main :: IO ()
main = do
  [n, m] <- getInts

  rest <- BS.getContents
  let numbers = map fst (mapMaybe BS.readInt (BS.words rest))
      pairs (a : b : xs) = (a, b) : pairs xs
      pairs _ = []
      edges = take m (pairs numbers)
      g = accumArray (flip (:)) [] (1, n) edges :: Graph

  indeg <- newArray (bounds g) 0 :: IO IntArray
  forM_ (concat (elems g)) $ \v -> do
    d <- readArray indeg v
    writeArray indeg v (d + 1)

  dp <- newArray (bounds g) 0 :: IO IntArray

  starts <- filterM (\v -> (== 0) <$> readArray indeg v) (indices g)
  solve g indeg dp starts

  getElems dp >>= print . maximum
