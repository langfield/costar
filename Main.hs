-- A simple Haskell program to implement a text-based Tic Tac Toe game

module Main where

import Control.Monad
import Data.List (intercalate, transpose)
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

type Coord = (Natural, Natural)
data Player = X | O deriving (Eq, Show)

data State = Won Player | Draw | Retry Player Board | Continue Player Board deriving (Eq, Show)

data Input = Init | Stop | Input Player Board String deriving (Eq, Show)

-- data Result = Won Player | Draw | Unfinished Player Board deriving (Eq, Show)

prompt :: Player -> IO ()
prompt who = putStrLn $ "Player " ++ show who ++ ", enter your move (row and column separated by a space):"

talk :: State -> IO Input
talk Draw               = Stop <$ putStrLn "Draw!"
talk (Won who)          = Stop <$ putStrLn ("Player " ++ show who ++ " wins!")
talk (Retry who xss)    = Input who xss <$> getLine <* prompt who <* putStrLn "Invalid move. Try again."
talk (Continue who xss) = Input who xss <$> getLine <* prompt who

winner :: Board -> Maybe Player
winner = undefined

-- classify :: Board -> Result

move :: Player -> Board -> Maybe Coord -> State
move player xss mcoord =
  case winner xss of
    Just X -> Won X
    Just O -> Won O
    Nothing -> Draw

parse :: String -> Maybe Coord
parse s =
  case map read (words s) of
    [i,j] | i < 3 && j < 3 -> Just (i,j)
    _ -> Nothing

loop :: Input -> IO ()
loop Stop              = pure ()
loop Init              = talk (Continue X defaultBoard) >>= loop
loop (Input who xss s) = talk (move who xss (parse s))  >>= loop

main :: IO ()
main = putStrLn "Welcome to Tic Tac Toe!" >> loop Init
