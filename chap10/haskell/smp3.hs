import Data.Maybe (fromMaybe)
import Data.Sequence (Seq, ViewR (..), (|>))
import Data.Sequence qualified as Seq

newtype Heap = Heap (Seq Int)

empty :: Heap
empty = Heap Seq.empty

push :: Int -> Heap -> Heap
push x (Heap h) = Heap (siftUp (Seq.length h) (h |> x))
 where
  siftUp :: Int -> Seq Int -> Seq Int
  siftUp i s
    | i > 0 && parent < x = siftUp p (Seq.update i parent s)
    | otherwise = Seq.update i x s
   where
    p = (i - 1) `div` 2
    parent = Seq.index s p

top :: Heap -> Int
top (Heap h) = fromMaybe (-1) (Seq.lookup 0 h)

pop :: Heap -> Heap
pop (Heap h) = case Seq.viewr h of
  EmptyR -> Heap h
  rest :> x -> Heap (siftDown 0 rest)
   where
    siftDown :: Int -> Seq Int -> Seq Int
    siftDown i s
      | c1 >= Seq.length s = placeAt i s
      | Seq.index s c <= x = placeAt i s
      | otherwise = siftDown c (Seq.update i (Seq.index s c) s)
     where
      c1 = 2 * i + 1
      c2 = 2 * i + 2
      c
        | c2 < Seq.length s && Seq.index s c2 > Seq.index s c1 = c2
        | otherwise = c1
    placeAt i s
      | Seq.null s = s
      | otherwise = Seq.update i x s

main :: IO ()
main = do
  let h1 = foldl (flip push) empty [5, 3, 7, 1]
  print (top h1)

  let h2 = pop h1
  print (top h2)

  let h3 = push 11 h2
  print (top h3)
