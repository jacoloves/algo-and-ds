import Data.Array

memo :: Array Int Int
memo = listArray (0, 49) [fibo n | n <- [0 .. 49]]

fibo :: Int -> Int
fibo 0 = 0
fibo 1 = 1
fibo n = memo ! (n - 1) + memo ! (n - 2)

main :: IO ()
main = do
  mapM_ printTerm [2 .. 49]
 where
  printTerm n = putStrLn (show n ++ " 項目: " ++ show (memo ! n))
