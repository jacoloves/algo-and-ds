import Control.Monad (filterM)
import Data.Array (Array, accumArray, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.ByteString.Char8 qualified as BS
import Data.Maybe (mapMaybe)

type Graph = Array Int [Int]

type State = (Int, Int)

type Dist = IOUArray State Int

bfs :: Graph -> Dist -> Int -> [State] -> IO ()
bfs _ _ _ [] = return ()
bfs g dist d frontier = do
  let candidates =
        [(next, (r + 1) `mod` 3) | (v, r) <- frontier, next <- g ! v]

  found <- filterM discover candidates

  bfs g dist (d + 1) found
 where
  discover state = do
    old <- readArray dist state
    if old /= -1
      then return False
      else do
        writeArray dist state (d + 1)
        return True

parseInts :: BS.ByteString -> [Int]
parseInts = map fst . mapMaybe BS.readInt . BS.words

main :: IO ()
main = do
  [n, m] <- parseInts <$> BS.getLine

  numbers <- parseInts <$> BS.getContents
  let pairs (a : b : xs) = (a, b) : pairs xs
      pairs _ = []
      (edges, rest) = splitAt m (pairs numbers)
      (s, t) = head rest
      g = accumArray (flip (:)) [] (1, n) edges :: Graph

  dist <- newArray ((1, 0), (n, 2)) (-1) :: IO Dist

  writeArray dist (s, 0) 0
  bfs g dist 0 [(s, 0)]

  readArray dist (t, 0) >>= print
