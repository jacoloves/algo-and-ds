fibs :: [Int]
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

main :: IO ()
main =
  mapM_ printTerm [2 .. 49]
 where
  printTerm n = putStrLn (show n ++ " 項目: " ++ show (fibs !! n))
