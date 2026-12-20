import Data.List (foldl')

value :: [Int]
value = [500, 100, 50, 10, 5, 1]

countCoins :: Int -> [Int] -> Int
countCoins x as = snd (foldl' step (x, 0) (zip value as))
 where
  step :: (Int, Int) -> (Int, Int) -> (Int, Int)
  step (rest, result) (v, a) = (rest - v * add, result + add)
   where
    add = min (rest `div` v) a

  main :: IO ()
  main = do
    x : as <- map read . words <$> getContents
    print (countCoins x (take 6 as))
