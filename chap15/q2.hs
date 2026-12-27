import Control.Monad (foldM)
import Data.Array.Base (UArray (UArray))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Array.Unboxed (UArray, listArray, (!))
import Data.ByteString.Char8 qualified as BS
import Data.List (sort)
import Data.Maybe (mapMaybe)

type Edge = (Int, Int, Int)

type Parent = IOUArray Int Int

type Size = IOUArray Int Int

root :: Parent -> Int -> IO Int
root par x = do
  p <- readArray par x
  if p == -1
    then return x
    else do
      r <- root par p
      writeArray par x r
      return r

unite :: Parent -> Size -> Int -> Int -> IO Bool
unite par siz x y = do
  rx <- root par x
  ry <- root par y
  if rx == ry
    then return False
    else do
      sx <- readArray siz rx
      sy <- readArray siz ry
      let (big, small) = if sx < sy then (ry, rx) else (rx, ry)
      writeArray par small big
      writeArray siz big (sx + sy)
      return True

countLightEdges :: Int -> [Edge] -> Int -> IO Int
countLightEdges n edges x = do
  par <- newArray (1, n) (-1) :: IO Parent
  siz <- newArray (1, n) 1 :: IO Size

  let step count (u, v, w)
        | w > x = return count
        | otherwise = do
            merged <- unite par siz u v
            return (if merged then count + 1 else count)

  foldM step 0 edges

search :: (Int -> IO Bool) -> Int -> Int -> IO Int
search ok left right
  | left >= right = return left
  | otherwise = do
      let mid = (left + right) `div` 2
      result <- ok mid
      if result
        then search ok left mid
        else search ok (mid + 1) right

solve :: Int -> [Edge] -> IO Int
solve n edges = do
  let m = length edges
      weights = listArray (0, m - 1) (sort [w | (_, _, w) <- edges]) :: UArray Int Int
      need = (n - 1) `div` 2 + 1
      ok i = (>= need) <$> countLightEdges n edges (weights ! i)

  index <- search ok 0 (m - 1)
  return (weights ! index)

run :: [Int] -> IO ()
run (n : m : xs)
  | n /= 0 = do
      let triples (a : b : c : ys) = (a, b, c) : triples ys
          triples _ = []
          (body, rest) = splitAt (3 * m) xs
      solve n (triples body) >>= print
      run rest
run _ = return ()

main :: IO ()
main = do
  input <- BS.getContents
  run (map fst (mapMaybe BS.readInt (BS.words input)))
