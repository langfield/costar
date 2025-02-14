import Data.Char (isDigit)

import Control.Arrow
import Control.Monad
import Data.Functor
import Data.Maybe
import Text.Read

main :: IO ()
main = play (replicate 9 '_') 'X'

play :: String -> Char -> IO ()
play board' player' = do
  putStrLn $ unlines [ take 3 (drop (3 * r) board') | r <- [0, 3, 6] ]
  go board' player'
  where
    go board player
      | win board = putStrLn ("Player " ++ [opp player] ++ " wins!")
      | '_' `notElem` board = putStrLn "Draw!"
      | otherwise = do
          putStrLn ("Player " ++ [player] ++ " move:")
          input <- getLine <&> (words >>> mapMaybe readMaybe >>> filter (<3))
          case input of
            [r, c]
              | let i = 3 * r + c,
                board !! i == '_' ->
                  play (take i board ++ [player] ++ drop (i + 1) board) (opp player)
            _ -> putStrLn "Invalid input/move" >> play board player

opp :: Char -> Char
opp 'X' = 'O'
opp _   = 'X'

win :: String -> Bool
win board = any (\(i, j, k) ->
                   board !! i /= '_' &&
                   board !! i == board !! j &&
                   board !! j == board !! k)
         [ (0,1,2), (3,4,5), (6,7,8),
           (0,3,6), (1,4,7), (2,5,8),
           (0,4,8), (2,4,6) ]
