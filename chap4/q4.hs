import Control.Monad (forM_)

fiboCount :: Int -> (Int, Int)
fiboCount 0 = (0, 1)
fiboCount 1 = (1, 1)
fiboCount n =
  let (a, ca) = fiboCount (n - 1)
      (b, cb) = fiboCount (n - 2)
   in (a + b, ca + cb + 1)

fibs :: [Int]
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

main :: IO ()
main = do
  let phi = (1 + sqrt 5) / 2 :: Double
  forM_ [0 .. 30] $ \n -> do
    let (_, c) = fiboCount n
        ok = c == 2 * (fibs !! (n + 1)) - 1
        ratio = fromIntegral c / phi ^ n :: Double
    putStrLn $
      show n
        ++ " 項目: 呼び出し "
        ++ show c
        ++ " 回, 式との一致="
        ++ (if ok then "OK" else "NG")
        ++ ", C/phi^N="
        ++ show ratio
