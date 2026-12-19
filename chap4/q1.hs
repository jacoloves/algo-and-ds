tribo :: Int -> Int
tribo 0 = 0
tribo 1 = 0
tribo 2 = 1
tribo n = tribo (n - 1) + tribo (n - 2) + tribo (n - 3)

main :: IO ()
main = do
  n <- readLn
  print (tribo n)
