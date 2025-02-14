import Text.Read

data Player = X | O deriving (Eq, Show)

main :: IO ()
main = play (replicate 9 "_") X

play :: [String] -> Player -> IO ()
play zs player = do
  -- putStrLn "\n123\n456\n789\n"
  putStrLn $ unlines [ concat (take 3 (drop r zs)) | r <- [0, 3, 6] ]
  go zs player
  where
    go board who
      | win X board = putStrLn "Player X wins!"
      | win O board = putStrLn "Player O wins!"
      | "_" `notElem` board = putStrLn "Draw!"
      | otherwise = putStrLn ("Player " ++ show who ++ " move:") >> getLine >>= \input ->
          case readMaybe $ "(" ++ input ++ ")" of
            Just (i,j)
              | 0 <= i && 0 <= j && i <= 2 && j <= 2
              , (xs, "_":ys) <- splitAt (3*i+j) board
                -> play (xs ++ [show who] ++ ys) (if who == X then O else X)
            _ -> putStrLn "Invalid input/move" >> play board who

win :: Player -> [String] -> Bool
win who board = any (\(i,j,k) -> all (== show who) [board !! i, board !! j, board !! k])
  [(0,1,2),(3,4,5),(6,7,8),(0,3,6),(1,4,7),(2,5,8),(0,4,8),(2,4,6)]
