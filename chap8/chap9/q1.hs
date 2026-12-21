import Control.Monad (foldM)
import Text.Read (readMaybe)

apply :: String -> Int -> Int -> Either String Int
apply "+" a b = Right (a + b)
apply "-" a b = Right (a - b)
apply "*" a b = Right (a * b)
apply "/" _ 0 = Left "error: 0 で割ろうとしました。式の割る数を確認してください。"
apply "/" a b = Right (a `quot` b)
apply op _ _ = Left ("error: 不明な演算子です: " ++ op)

step :: [Int] -> String -> Either String [Int]
step stack token
  | token `elem` ["+", "-", "*", "/"] =
      case stack of
        b : a : rest -> do
          result <- apply token a b
          Right (result : rest)
        _ -> Left ("error: 演算子 " ++ token ++ " の前に数値が2つ必要です。")
  | otherwise =
      case readMaybe token of
        Just n -> Right (n : stack)
        Nothing -> Left ("error: 数値でも演算子でもありません: " ++ token)

evalRPN :: String -> Either String Int
evalRPN expr = do
  stack <- foldM step [] (words expr)
  case stack of
    [result] -> Right result
    _ -> Left "error: 式が不完全です。数値と演算子の数を確認してください。"

main :: IO ()
main = do
  expr <- getLine
  putStrLn $ either id show (evalRPN expr)
