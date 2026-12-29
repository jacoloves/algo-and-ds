import Control.Monad (foldM, replicateM)
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Array.Unboxed (UArray, assocs, bounds, inRange, listArray, (!))
import Data.Sequence (Seq (Empty, (:<|)), (<|), (|>))
import Data.Sequence qualified as Seq

type Pos = (Int, Int)

type Maze = UArray Pos Char

type Dist = IOUArray Pos Int

neighbors :: Maze -> Pos -> [Pos]
neighbors maze (h, w) =
  filter (inRange (bounds maze)) [(h - 1, w), (h + 1, w), (h, w - 1), (h, w + 1)]

bfs :: Maze -> Dist -> Seq Pos -> IO ()
bfs _ _ Empty = return ()
bfs maze dist (p :<| rest) = do
  d <- readArray dist p

  que <- foldM (relax d) rest (neighbors maze p)

  bfs maze dist que
 where
  relax d que q = do
    let cost = if maze ! q == '#' then 1 else 0
        nd = d + cost
    old <- readArray dist q

    if nd >= old
      then return que
      else do
        writeArray dist q nd
        return (if cost == 0 then q <| que else que |> q)

main :: IO ()
main = do
  [h, w] <- map read . words <$> getLine
  rows <- replicateM h getLine

  let maze = listArray ((0, 0), (h - 1, w - 1)) (concat rows) :: Maze
      find c = head [p | (p, x) <- assocs maze, x == c]
      start = find 's'
      goal = find 'g'

  dist <- newArray (bounds maze) maxBound :: IO Dist
  writeArray dist start 0
  bfs maze dist (Seq.singleton start)

  readArray dist goal >>= print
