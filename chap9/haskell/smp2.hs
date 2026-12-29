import Data.Array.IO
import Data.IORef

maxSize :: Int
maxSize = 100000

data Queue = Queue
  { qu :: IOUArray Int Int
  , headRef :: IORef Int
  , tailRef :: IORef Int
  }

newQueue :: IO Queue
newQueue = do
  arr <- newArray (0, maxSize - 1) 0
  h <- newIORef 0
  t <- newIORef 0
  return (Queue arr h t)

nextIndex :: Int -> Int
nextIndex i = (i + 1) `mod` maxSize

isEmpty :: Queue -> IO Bool
isEmpty q = do
  h <- readIORef (headRef q)
  t <- readIORef (tailRef q)
  return (h == t)

isFull :: Queue -> IO Bool
isFull q = do
  h <- readIORef (headRef q)
  t <- readIORef (tailRef q)
  return (h == nextIndex t)

enqueue :: Queue -> Int -> IO ()
enqueue q x = do
  full <- isFull q
  if full
    then putStrLn "error: queue is full."
    else do
      t <- readIORef (tailRef q)
      writeArray (qu q) t x
      writeIORef (tailRef q) (nextIndex t)

dequeue :: Queue -> IO Int
dequeue q = do
  empty <- isEmpty q
  if empty
    then do
      putStrLn "error: queue is empty."
      return (-1)
    else do
      h <- readIORef (headRef q)
      res <- readArray (qu q) h
      writeIORef (headRef q) (nextIndex h)
      return res

main :: IO ()
main = do
  q <- newQueue

  enqueue q 3
  enqueue q 5
  enqueue q 7

  dequeue q >>= print
  dequeue q >>= print

  enqueue q 9
