func :: Int -> IO Int
func n = do
  putStrLn ("func(" ++ show n ++ ") を呼び出しました")

  if n == 0
    then return 0
    else do
      r <- func (n - 1)
      let result = n + r
      putStrLn (show n ++ " までの和= " ++ show result)
      return result

main :: IO ()
main = do
  _ <- func 5
  return ()
