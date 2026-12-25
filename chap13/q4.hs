import Control.Monad (filterM, forM_, replicateM, when)
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Array.IO.Internals (IOUArray (IOUArray))
import Data.Array.Unboxed (UArray, assocs, bounds, inRange, listArray, (!))
import Data.Sequence (Seq (Empty, (:<|)), (|>))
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

  let open = filter (\q -> maze ! q /= '#') (neighbors maze p)
  found <- filterM (discover (d + 1)) open

  bfs maze dist (foldl (|>) rest found)
 where
  discover nd q = do
    old <- readArray dist q
    if old /= -1
      then return False
      else do
        writeArray dist q nd
        return True

restore :: Maze -> Dist -> Pos -> Int -> IO [Pos]
restore _ _ _ 0 = return []
restore maze dist p d = do
  prevs <- filterM (\q -> (== d - 1) <$> readArray dist q) (neighbors maze p)
  case prevs of
    (q : _) -> (q :) <$> restore maze dist q (d - 1)
    [] -> return []

main :: IO ()
main = do
  [h, w] <- map read . words <$> getLine
  rows <- replicateM h getLine

  let maze = listArray ((0, 0), (h - 1, w - 1)) (concat rows) :: Maze
      find c = head [p | (p, x) <- assocs maze, x == c]
      start = find 'S'
      goal = find 'G'

  dist <- newArray (bounds maze) (-1)
  writeArray dist start 0
  bfs maze dist (Seq.singleton start)

  steps <- readArray dist goal
  print steps

  when (steps /= -1) $ do
    path <- restore maze dist goal steps

    view <- newArray (bounds maze) '.' :: IO (IOUArray Pos Char)
    forM_ (assocs maze) $ \(p, c) -> writeArray view p c
    forM_ path $ \p ->
      when (p /= start) $ writeArray view p '*'

    forM_ [0 .. h - 1] $ \i -> do
      row <- mapM (\j -> readArray view (i, j)) [0 .. w - 1]
      putStrLn row
