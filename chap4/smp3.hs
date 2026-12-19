fibo :: Int -> IO Int
fibo n = do
  putStrLn ("fibo(" ++ show n ++ ") を呼び出しました")

  if n == 0
    then return 0
    else
      if n == 1
        then return 1
        else do
          a <- fibo (n - 1)
          b <- fibo (n - 2)
          let result = a + b
          putStrLn (show n ++ " 項目 = " ++ show result)
          return result

main :: IO ()
main = do
  _ <- fibo 6
  return ()
