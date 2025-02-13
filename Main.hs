-- A simple Haskell program to implement a text-based Tic Tac Toe game
module Main where

import Control.Arrow ((>>>))
import Data.List (intercalate, transpose)
import Data.Maybe (mapMaybe)
import Data.Functor ((<&>))

import Numeric.Natural (Natural)

import Text.Read (readMaybe)

type Board = [[String]]
type Input = [Natural]
data Player = X | O deriving (Eq, Show)

set :: Applicative f => Natural -> (a -> f a) -> [a] -> f [a]
set _ _ []     = pure []
set 0 f (x:xs) = f x  <&> (:xs)
set i f (x:xs) = (x:) <$> set (i-1) f xs

move :: Player -> Board -> Input -> Maybe Board
move who board input
  | [i,j] <- input = (set i . set j) place board
  | otherwise      = Nothing
  where
    place " " = Just (show who)
    place  _  = Nothing

won :: Player -> Board -> Bool
won who board
  | any isWin board = True
  | any isWin (transpose board) = True
  | isWin [board !!! (i,i)   | i <- [0..2]] = True
  | isWin [board !!! (i,2-i) | i <- [0..2]] = True
  | otherwise = False
  where
    isWin = all (== show who)
    xss !!! (i,j) = xss !! i !! j

prompt :: Player -> IO Input
prompt who = putStrLn msg >> getLine <&> (words >>> mapMaybe readMaybe >>> filter (<= 2))
  where msg = "Player " ++ show who ++ ", enter your move (row and column separated by a space):"

loop :: Player -> Board -> IO ()
loop who board
  | isDraw  board = printBoard >> putStrLn "Draw!"
  | X `won` board = printBoard >> putStrLn "Player X wins!"
  | O `won` board = printBoard >> putStrLn "Player O wins!"
  | otherwise     = printBoard >> prompt who >>= (move who board >>> validate who)
  where
    isDraw = all (all (`elem` [show X, show O]))
    printBoard = putStrLn $ intercalate "\n-+-+-\n" $ map (intercalate "|") board

    validate _ Nothing = putStrLn "Invalid move. Try again." >> loop who board
    validate X (Just board') = loop O board'
    validate O (Just board') = loop X board'

main :: IO ()
main = putStrLn "Welcome to Tic Tac Toe!" >> loop X [[" ", " ", " "],[" ", " ", " "],[" ", " ", " "]]
