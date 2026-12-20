import System.IO

search :: Int -> Int -> IO Int
search left right
  | right - left <= 1 = return left
  | otherwise = do
      let mid = left + (right - left) `div` 2

      putStrLn $ "Is the age less than " ++ show mid ++ " ? (yes/no)"
      ans <- getLine

      if ans == "yes"
        then search left mid
        else search mid right

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  putStrLn "Start Game!"

  age <- search 20 36

  putStrLn $ "The age is " ++ show age ++ "!"
