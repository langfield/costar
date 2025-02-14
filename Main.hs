-- A simple Haskell program to implement a text-based Tic Tac Toe game
module Main where

import Control.Arrow ((>>>), (&&&))
import Control.Monad ((<=<))

import Data.List (intercalate, transpose)
import Data.Maybe
import Data.Functor ((<&>))
import Data.Map.Strict (Map, (!?))

import Numeric.Natural (Natural)

import Text.Read (readMaybe)

import qualified Data.Map.Strict as M

type Coord = (Natural, Natural)
type Board = Map Coord String
type Input = [Natural]
data Player = X | O deriving (Eq, Show)

matrix :: Board -> [[String]]
matrix board = [[fromMaybe " " (board !? (i,j)) | j <- [0..2]] | i <- [0..2]]

won :: Player -> Board -> Bool
won x b = any (all ((== Just (show x)) . (`M.lookup` b))) $
     [[(r,c) | c <- [0..2]] | r <- [0..2]]
  ++ [[(r,c) | r <- [0..2]] | c <- [0..2]]
  ++ [[(i,i) | i <- [0..2]], [(i,2-i) | i <- [0..2]]]

move :: String -> Board -> Input -> Maybe Board
move who board [i,j] = M.alterF (maybe (Just (Just who)) (const Nothing)) (i,j) board
move _ _ _ = Nothing

prompt :: Player -> IO Input
prompt who = putStrLn msg >> getLine <&> (words >>> mapMaybe readMaybe >>> filter (<= 2))
  where msg = "Player " ++ show who ++ ", enter your move (row and column separated by a space):"

loop :: Player -> Board -> IO ()
loop who board
  | isDraw  board = printBoard >> putStrLn "Draw!"
  | X `won` board = printBoard >> putStrLn "Player X wins!"
  | O `won` board = printBoard >> putStrLn "Player O wins!"
  | otherwise     = printBoard >> prompt who >>= (move (show who) board >>> validate who)
  where
    isDraw = (== 9) . M.size
    printBoard = putStrLn $ intercalate "\n-+-+-\n" $ map (intercalate "|") $ matrix board

    validate _ Nothing = putStrLn "Invalid move. Try again." >> loop who board
    validate X (Just board') = loop O board'
    validate O (Just board') = loop X board'

main :: IO ()
main = putStrLn "Welcome to Tic Tac Toe!" >> loop X M.empty
