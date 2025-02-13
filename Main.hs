-- A simple Haskell program to implement a text-based Tic Tac Toe game

module Main where

import Control.Arrow ((>>>))
import Data.List
import Data.Maybe
import Data.Functor

import Numeric.Natural (Natural)

type Board = [[String]]
type Input = [Natural]
data Player = X | O deriving (Eq, Show)
data Result = Old Board | New Board deriving (Eq, Show)

defaultBoard :: Board
defaultBoard = replicate 3 (replicate 3 " ")

set :: Natural -> (a -> Maybe a) -> [a] -> Maybe [a]
set _ _ []     = Just []
set 0 f (x:xs) = f x  <&> (:xs)
set i f (x:xs) = (x:) <$> set (i-1) f xs

move :: Player -> Board -> Input -> Result
move who board [i,j] = maybe (Old board) New $ (set i . set j) (place (show who)) board
move _   board _     = Old board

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

loop :: Player -> Board -> IO ()
loop who board
  | isDraw  board = printBoard >> putStrLn "Draw!"
  | X `won` board = printBoard >> putStrLn "Player X wins!"
  | O `won` board = printBoard >> putStrLn "Player O wins!"
  | otherwise     = printBoard >> prompt who >>= (move who board >>> validate who)
  where
    isDraw = all (all (`elem` [show X, show O]))
    printBoard = putStrLn $ intercalate "\n-+-+-\n" $ map (intercalate "|") board

validate :: Player -> Result -> IO ()
validate who (Old board ) = putStrLn "Invalid move. Try again." >> loop who board
validate X   (New board') = loop O board'
validate O   (New board') = loop X board'

parse :: String -> [Natural]
parse = filter (<= 2) . map read . words

main :: IO ()
main = putStrLn "Welcome to Tic Tac Toe!" >> loop X defaultBoard
