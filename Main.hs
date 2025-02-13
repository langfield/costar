-- A simple Haskell program to implement a text-based Tic Tac Toe game

module Main where

import Data.List
import Data.Functor

import Numeric.Natural (Natural)

type Board = [[String]]
type Input = [Natural]
data Player = X | O deriving (Eq, Show)
data Result = Start | Invalid | Go Board deriving (Eq, Show)

defaultBoard :: Board
defaultBoard = replicate 3 (replicate 3 " ")

printBoard :: Board -> String
printBoard = intercalate "\n-+-+-\n" . map (intercalate "|")

set :: Natural -> (a -> Maybe a) -> [a] -> Maybe [a]
set _ _ []     = Just []
set 0 f (x:xs) = f x  <&> (:xs)
set i f (x:xs) = (x:) <$> set (i-1) f xs

move :: Player -> Input -> [[String]] -> Maybe [[String]]
move who [i,j] = (set i . set j) (place (show who))
move _   _     = const Nothing

place :: String -> String -> Maybe String
place s " " = Just s
place _  _  = Nothing

won :: Player -> Board -> Bool
won who board
  | any rowWin board = True
  | any rowWin (transpose board) = True
  | rowWin [board !!! (i,i) | i <- [0..2]] = True
  | rowWin [board !!! (i,2-i) | i <- [0..2]] = True
  | otherwise = False
  where
    rowWin = all (== show who)
    xss !!! (i,j) = xss !! i !! j

prompt :: Player -> IO Input
prompt who = putStrLn msg >> getLine <&> parse
  where msg = "Player " ++ show who ++ ", enter your move (row and column separated by a space):"

loop :: Player -> Board -> Input -> IO ()
loop who board input
  | isDraw  board = putStrLn (printBoard board) >> putStrLn "Draw!"
  | X `won` board = putStrLn (printBoard board) >> putStrLn "Player X wins!"
  | O `won` board = putStrLn (printBoard board) >> putStrLn "Player O wins!"
  | Nothing     <- move who input board = loop who  board  =<< prompt who  <* putStrLn "Invalid move. Try again."
  | Just board' <- move who input board = loop who' board' =<< prompt who'
  where
    who' = if who == X then O else X
    isDraw = all (all (`notElem` [show X, show O]))

parse :: String -> [Natural]
parse = filter (<= 2) . map read . words

main :: IO ()
main = putStrLn "Welcome to Tic Tac Toe!" >> prompt X >> getLine >>= loop X defaultBoard . parse
