-- A simple Haskell program to implement a text-based Tic Tac Toe game

module Main where

import Control.Monad
import Data.List (intercalate, transpose)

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

main :: IO ()
main = do
    putStrLn "Welcome to Tic Tac Toe!"
    playGame defaultBoard "X"

type Coord = Int
data Player = X | O deriving (Eq, Show)

data State = Won Player | Draw | Retry Player Board | Continue Player Board deriving (Eq, Show)

data Input = Init | Stop | Input Player Board String deriving (Eq, Show)

prompt :: State -> IO Input
prompt Draw               = Stop <$ putStrLn "Draw!"
prompt (Won who)          = Stop <$ putStrLn ("Player " ++ show who ++ " wins!")
prompt (Retry who xss)    = Input who xss <$> getLine <* putStrLn "Invalid move. Try again."
prompt (Continue who xss) = Input who xss <$> getLine

update :: Player -> Board -> String -> State
update who xss s = Draw

loop :: Input -> IO ()
loop Stop              = pure ()
loop Init              = prompt (Continue X defaultBoard) >>= loop
loop (Input who xss s) = prompt (update who xss s)        >>= loop
