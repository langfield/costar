import Data.Maybe
import Text.Read

main :: IO ()
main = play "_________" 'X'

play :: String -> Char -> IO ()
play xss player = do
  putStrLn $ unlines [ take 3 (drop (3 * r) xss) | r <- [0, 3, 6] ]
  go xss player
  where
    go board who
      | win 'X' board = putStrLn "Player X wins!"
      | win 'O' board = putStrLn "Player O wins!"
      | '_' `notElem` board = putStrLn "Draw!"
      | otherwise = putStrLn ("Player " ++ [who] ++ "move:") >> getLine >>= \input -> do
          case filter (<3) . mapMaybe readMaybe . words $ input of
            [i,j] | (xs, '_':ys) <- splitAt (3*i+j) board -> play (xs ++ (who:ys)) (opp who)
            _ -> putStrLn "Invalid input/move" >> play board who

opp :: Char -> Char
opp 'X' = 'O'
opp _   = 'X'

win :: Char -> String -> Bool
win who board = any (\(i,j,k) -> all (== who) [board !! i, board !! j, board !! k])
  [(0,1,2),(3,4,5),(6,7,8),(0,3,6),(1,4,7),(2,5,8),(0,4,8),(2,4,6)]
