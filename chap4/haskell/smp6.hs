func :: Int -> [Int] -> Bool
func w [] = w == 0
func w (x : xs) = func w xs || func (w - x) xs

main :: IO ()
main = do
  (n : w : rest) <- map read . words <$> getContents
  let a = take n rest
  putStrLn (if func w a then "Yes" else "No")
