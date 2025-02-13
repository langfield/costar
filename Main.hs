-- A simple Haskell program to implement a text-based Tic Tac Toe game

module Main where

import Control.Monad

import Data.List (intercalate, transpose)
import Data.Functor ((<&>))

import Numeric.Natural (Natural)

import Text.Read (readMaybe)

type Board = [[String]]

defaultBoard :: Board
defaultBoard = replicate 3 (replicate 3 " ")

printBoard :: Board -> String
printBoard = intercalate "\n-+-+-\n" . map (intercalate "|")

isValidMove :: Board -> Int -> Int -> Bool
isValidMove board row col =
  let isInBounds = row >= 0 && row < 3 && col >= 0 && col < 3
      isEmptySpace = (board !! row !! col == " ")
   in isInBounds && isEmptySpace


makeMove :: Board -> Int -> Int -> String -> Board
makeMove board row col player =
  zipWith
    ( \rowIndex curRow ->
        zipWith
          ( \colIndex val ->
              if row == rowIndex && col == colIndex
                then player
                else val
          )
          [0 ..]
          curRow
    )
    [0 ..]
    board

checkWinner :: Board -> String -> Bool
checkWinner board player =
    any (all (== player)) board || -- Rows
    any (all (== player)) (transpose board) || -- Columns
    all (== player) [board !! i !! i | i <- [0..2]] || -- Diagonal
    all (== player) [board !! i !! (2 - i) | i <- [0..2]] -- Anti-diagonal

playGame :: Board -> String -> IO ()
playGame board currentPlayer = do
    putStrLn $ printBoard board
    putStrLn $ "Player " ++ currentPlayer ++ ", enter your move (row and column separated by a space):"
    input <- getLine
    let [row, col] = map read (words input)
    if isValidMove board row col
        then do
            let newBoard = makeMove board row col currentPlayer
            if checkWinner newBoard currentPlayer
                then do
                    putStrLn $ printBoard newBoard
                    putStrLn $ "Player " ++ currentPlayer ++ " wins!"
                else playGame newBoard (if currentPlayer == "X" then "O" else "X")
        else do
            putStrLn "Invalid move. Try again."
            playGame board currentPlayer

type Input = [Natural]

data Player = X | O deriving (Eq, Show)
data Result = Start | Invalid | Go Board deriving (Eq, Show)

prompt :: Player -> IO String
prompt who = putStrLn ("Player " ++ show who ++ ", enter your move (row and column separated by a space):") >> getLine

loop :: Player -> Board -> Input -> IO ()
loop who board input
  | isDraw  board = putStrLn "Draw!"
  | X `won` board = putStrLn "Player X wins!"
  | O `won` board = putStrLn "Player O wins!"
  | Nothing     <- result = invalid >> prompt who' >>= loop who' board  . parse
  | Just board' <- result =            prompt who' >>= loop who' board' . parse
  where
    who'    = next who
    result  = play who input board
    invalid = putStrLn "Invalid move. Try again."

won = undefined
next = undefined
isDraw = undefined

play :: Player -> Input -> Board -> Maybe Board
play = undefined

parse :: String -> [Natural]
parse = filter (<= 2) . map read . words

main :: IO ()
main = putStrLn "Welcome to Tic Tac Toe!" >> prompt X >> getLine >>= loop X defaultBoard . parse
