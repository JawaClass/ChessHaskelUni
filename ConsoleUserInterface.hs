{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE BinaryLiterals #-}

module ConsoleUserInterface (runCli) where

import Board
import Models
import StartBoard
import Helper
import Minimax

import Data.Bits (bit, (.&.), (.|.), shift, complement, zeroBits, testBit, countLeadingZeros, countTrailingZeros)
import Data.Word (Word64)

----------------------------------
--
-- console user interface 
-- call runCli from Main.hs
--
----------------------------------

runCli :: IO ()
runCli = do 
    putStrLn "Welcome to Chess - Normal !!!"
    putStrLn "White is top, Black is bottom"
    putStrLn "- - - - - - - - - - - -  - - - -"

    putStrLn "Do you want to play against Ai (1 -yes, 0 is no)"
    answer <- funcGetInput01
    let value = answer

    if value == 1 then loop getStartBoard True else loop getStartBoard False
    
-- | run the gameloop and handle user interface
loop :: Board -> Bool -> IO ()
loop board aiAct = do
    if aiAct && (turn board) == 1 
        then do
        putStrLn "AI Black Bottom is playing "
        let newBoard = doAiMove board
        putStrLn " AI Moved: "
        funcPrintBoard newBoard
        checkIfGameOver newBoard (currentBoardResult newBoard) aiAct
        else playerTurn board aiAct

playerTurn :: Board -> Bool -> IO()
playerTurn board aiAct = do
    
    let currentTurn  = turn board
    putStrLn $ "Turn: "  ++ if currentTurn == 0 then "White (top)" else "Black (bottom)"
    
    putStrLn "Current Board: "
    funcPrintBoard board

    nBoard <- funcChooseMoveAndExecute board
    let newBoard = nBoard

    checkIfGameOver newBoard (currentBoardResult newBoard) aiAct

-- | Checks if the game is over or if its still running and
-- continues it if its still running otherwise it prints the result 
-- and ends the program
checkIfGameOver :: Board -> BoardResult -> Bool -> IO()
checkIfGameOver board Running aiAct = loop board aiAct
checkIfGameOver board CheckMate aiAct = do 
    if (turn board) == 0 then  putStrLn "Black Wins" else putStrLn "White Wins"
checkIfGameOver board StaleMate aiAct = do putStrLn "It is a draw"
checkIfGameOver board Draw aiAct = do putStrLn "It is a draw"
checkIfGameOver board Check aiAct = do
  putStrLn $ "Is Check: "  ++ if (turn board) == 0 then "White (top)"      else "Black (bottom)"
  (loop board aiAct)

-- | Function which lets a player decide which move they want to play
funcChooseMoveAndExecute :: Board -> IO (Board)
funcChooseMoveAndExecute board = do
    
    inputPosFrom <- funcChooseFromPosition board
    let posFrom = inputPosFrom
    let moves = allMoves board posFrom True

    putStrLn "Do you want to move a different Figure ? 1 -- yes 0 -- no"
    qinput <- funcGetInput01
    let answer = qinput
    if answer == 1 
        then funcChooseMoveAndExecute board
        else do
            putStrLn "Choose which Position you want to move to"
            inputPosTo <- funcGetinputPosition
            let posTo = inputPosTo
            if moves .&. (position2ULong posTo) == 0 
               then do
                    putStrLn "Bad Move. Try again ;/"
                    putStrLn ""
                    funcChooseMoveAndExecute board
               else do
                    putStrLn "Excellent move!"
                    putStrLn ""
                    return (makeMove posFrom posTo board)

-- | Function to let a Player choose which figure they want to move
funcChooseFromPosition :: Board -> IO (Position)
funcChooseFromPosition board = do
    
    putStrLn "Choose which figure you want to move "
    inputPosFrom <- funcGetinputPosition
    let posFrom = inputPosFrom

    let moves = allMoves board posFrom True
    if moves == 0 
        then do
            putStrLn "There are no possible moves for this position"
            funcChooseFromPosition board 
        else do
            putStrLn "Possible Moves: "
            print64BoardRepr (pieces2repr moves (replicate 64 "0") "1" 63)
            return (posFrom) 

-- | Function to get a input in the format (x,y). 
-- x and y have to be numbers from 0 - 7.
funcGetinputPosition :: IO (Position)
funcGetinputPosition = do
    putStrLn "Position (x,y):"
    inputPosFrom <- getLine
    let posFrom = (read inputPosFrom :: Position)
    if fst posFrom > 7 || fst posFrom < 0 then funcGetinputPosition 
    else if snd posFrom > 7 || snd posFrom < 0 then funcGetinputPosition 
    else return (posFrom)

-- | Function to get a input of either 0 or 1
funcGetInput01 :: IO (Int)
funcGetInput01 = do 
    putStrLn " 1 / 0"
    input <- getLine
    let result = (read input :: Int)
    if result == 0 || result == 1 then return (result) else funcGetInput01

-- | Prints the current board to console
funcPrintBoard :: Board -> IO ()
funcPrintBoard board = do 
    let whitePieces = white board
    let blackPieces = black board
     -- print board TODO: short and sweet 
    let printableBoard = (pieces2repr (queen whitePieces) (pieces2repr (king whitePieces) (pieces2repr (bishop whitePieces) (pieces2repr (knight whitePieces) (pieces2repr (rook whitePieces) (pieces2repr (pawn whitePieces) (pieces2repr (king blackPieces) (pieces2repr (queen blackPieces) (pieces2repr (bishop blackPieces) (pieces2repr (knight blackPieces) (pieces2repr (rook blackPieces) (pieces2repr (pawn blackPieces) (replicate 64 ".") "B" 63) "R" 63) "k" 63) "b" 63) "Q" 63) "K" 63) "B" 63)  "R" 63) "k" 63) "b" 63) "K" 63) "Q" 63)                              
    print64BoardRepr printableBoard





