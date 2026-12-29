import Data.Array

tribo :: Int -> Int
tribo n = memo ! n
 where
  memo :: Array Int Int
  memo = listArray (0, n) (map f [0 .. n])

  f 0 = 0
  f 1 = 0
  f 2 = 1
  f i = memo ! (i - 1) + memo ! (i - 2) + memo ! (i - 3)

main :: IO ()
main = do
  n <- readLn
  print (tribo n)
