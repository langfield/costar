import Text.Read

data Player = X | O deriving (Eq, Show)

main :: IO ()
main = play ["_","_","_","_","_","_","_","_","_"] X

play :: [String] -> Player -> IO ()
play boxes player = do
  putStrLn $ "\n012\n345\n678\n\n" ++ unlines [concat (take 3 (drop k boxes)) | k <- [0,3,6]]
  go boxes player
  where
    go board who
      | X   `won`     board = putStrLn "X wins!"
      | O   `won`     board = putStrLn "O wins!"
      | "_" `notElem` board = putStrLn "Draw!"
      | otherwise           = putStrLn (show who ++ "'s move:") >> getLine >>= \s ->
          case readMaybe s of
            Just i | 0 <= i, (xs, "_":ys) <- splitAt i board, let board' = xs ++ [show who] ++ ys
              -> play board' who'
            _ -> play board  who
          where who' = if who == X then O else X

won :: Player -> [String] -> Bool
won who board = any (\(i,j,k) -> all (== show who) [board !! i, board !! j, board !! k])
  [(0,1,2),(3,4,5),(6,7,8),(0,3,6),(1,4,7),(2,5,8),(0,4,8),(2,4,6)]
