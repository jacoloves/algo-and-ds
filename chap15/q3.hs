import Control.Monad (filterM, foldM, forM_, replicateM)
import Data.Array (listArray, (!))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.ByteString.Char8 qualified as BS
import Data.List (sort, sortOn)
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

type Result = (Int, Int, [Int])

kruskal :: Int -> [(Int, Edge)] -> Int -> IO Result
kruskal n sorted skip = do
  par <- newArray (1, n) (-1) :: IO Parent
  siz <- newArray (1, n) 1 :: IO Size

  let step res@(count, total, used) (i, (u, v, w))
        | i == skip = return res
        | otherwise = do
            merged <- unite par siz u v
            if merged
              then do
                let total' = total + w
                total' `seq` return (count + 1, total', i : used)
              else return res

  foldM step (0, 0, []) sorted

getInts :: IO [Int]
getInts = map fst . mapMaybe BS.readInt . BS.words <$> BS.getLine

getEdge :: IO Edge
getEdge = do
  [u, v, w] <- getInts
  return (u, v, w)

main :: IO ()
main = do
  [n, m] <- getInts
  edges <- replicateM m getEdge

  let table = listArray (0, m - 1) edges
      weight i = let (_, _, w) = table ! i in w
      sorted = sortOn (\(_, (_, _, w)) -> w) (zip [0 ..] edges)

  (_, best, used) <- kruskal n sorted (-1)

  let isEssential i = do
        (count, total, _) <- kruskal n sorted i
        return (count < n - 1 || total > best)

  essential <- filterM isEssential used

  putStrLn (show (length essential) ++ " " ++ show (sum (map weight essential)))
  forM_ (sort essential) $ \i -> do
    let (u, v, w) = table ! i
    putStrLn (unwords (map show [u, v, w]))
