import Control.Monad (foldM)

type State = ([Int], [(Int, Int)])

step :: State -> (Int, Char) -> Either String State
step (opens, pairs) (i, '(') = Right (i : opens, pairs)
step (j : rest, pairs) (i, ')') = Right (rest, (j, i) : pairs)
step ([], _) (i, ')') = Left (show i ++ "<D-c> 文字目の ')' に対応する '(' がありません。")
step _ (i, c) = Left (show i ++ " 文字目に括弧でない文字があります: " ++ [c])

matchParens :: String -> Either String [(Int, Int)]
matchParens s = do
  (opens, pairs) <- foldM step ([], []) (zip [1 ..] s)

  case opens of
    [] -> Right (reverse pairs)
    j : _ -> Left (show j ++ " 文字目の '(' が閉じられていません。")

main :: IO ()
main = do
  s <- getLine

  case matchParens s of
    Left message -> do
      putStrLn "No"
      putStrLn message
    Right pairs -> do
      putStrLn "Yes"
      mapM_ (\(l, r) -> putStrLn (show l ++ " " ++ show r)) pairs
