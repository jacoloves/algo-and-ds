import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Sequence (Seq (Empty, (:<|)), (<|), (|>))
import Data.Sequence qualified as Seq

type Dist = IOUArray Int Int

improve :: Dist -> Int -> Int -> IO Bool
improve dist next nd = do
  old <- readArray dist next
  if nd < old
    then do
      writeArray dist next nd
      return True
    else return False

bfs :: Int -> Dist -> Seq Int -> IO ()
bfs _ _ Empty = return ()
bfs k dist (r :<| rest) = do
  d <- readArray dist r

  let ten = (r * 10) `mod` k
  okTen <- improve dist ten d
  let que = if okTen then ten <| rest else rest

  let plus = (r + 1) `mod` k
  okPlus <- improve dist plus (d + 1)
  let que' = if okPlus then que |> plus else que

  bfs k dist que'

main :: IO ()
main = do
  k <- readLn :: IO Int

  dist <- newArray (0, k - 1) maxBound :: IO Dist

  let start = 1 `mod` k
  writeArray dist start 1
  bfs k dist (Seq.singleton start)

  readArray dist 0 >>= print
