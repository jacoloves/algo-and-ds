maxSize :: Int
maxSize = 1000000

data Stack = Stack Int [Int]

emptyStack :: Stack
emptyStack = Stack 0 []

isEmpty :: Stack -> Bool
isEmpty (Stack size _) = size == 0

isFull :: Stack -> Bool
isFull (Stack size _) = size == maxSize

push :: Int -> Stack -> IO Stack
push x stack@(Stack size xs)
  | isFull stack = do
      putStrLn "error: stack is full."
      return stack
  | otherwise = return (Stack (size + 1) (x : xs))

pop :: Stack -> IO (Int, Stack)
pop stack@(Stack size elems)
  | isEmpty stack = do
      putStrLn "error: stack is empy."
      return (-1, stack)
  | otherwise = return (head elems, Stack (size - 1) (drop 1 elems))

main :: IO ()
main = do
  s1 <- push 3 emptyStack
  s2 <- push 5 s1
  s3 <- push 7 s2

  (a, s4) <- pop s3
  print a
  (b, s5) <- pop s4
  print b

  _ <- push 9 s5
  return ()
