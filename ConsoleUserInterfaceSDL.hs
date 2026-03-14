{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE BinaryLiterals #-}
{-# LANGUAGE OverloadedStrings #-}

module ConsoleUserInterfaceSDL (runCliSDL) where

import SDL
import Data.Bits (bit, (.&.), (.|.), shift, complement, zeroBits, testBit, countLeadingZeros, countTrailingZeros)
import Data.Word (Word64)
import Foreign.C (CInt)

import Board
import Models
import StartBoard
import Helper
import Minimax
import Drawing




--debug = flip trace

----------------------------------
--
-- graphical user interface 
-- call runCliSDL from Main.hs
--
----------------------------------

runCliSDL :: IO ()
runCliSDL = do 
    putStrLn "Welcome to Chess - Normal !!!"
    putStrLn "White is top, Black is bottom"
    putStrLn ""
    putStrLn "Chessfields go"
    putStrLn " from (0,0) in top left"
    putStrLn " to   (7,7) in bottom right"
    putStrLn "- - - - - - - - - - - -  - - - -"
    
    -- get starting board
    let board = getStartBoard

    -- init sdl
    initializeAll
    let winConfig = defaultWindow { windowPosition = Absolute (P (V2 100 100)),
                                    windowInitialSize = V2 1000 1000 }
    window <- createWindow "Chess" winConfig
    renderer <- createRenderer window (-1) defaultRenderer
    drawBoard board renderer

    -- select game mode
    putStrLn "Do you want to play against Ai (1 -yes, 0 is no)"
    answer <- getLine
    let value = (read answer :: Int)
    
    -- start game loop
    if value == 1 then loop board True renderer else loop board False renderer
    
    -- close application
    destroyWindow window

-- | run the gameloop and handle user interface
loop :: Board -> Bool -> Renderer -> IO ()
loop board aiAct renderer = do
   
    drawBoard board renderer

    if aiAct && (turn board) == 1 then do
        -- prints if Ai Turn
        putStrLn $ "AI Black Bottom is playing "
        let newBoard = doAiMove board
        putStrLn $ "AI Moved: "
        funcPrintBoard newBoard
        checkIfGameOver newBoard (currentBoardResult newBoard) aiAct renderer
    else playerTurn board aiAct renderer

playerTurn :: Board -> Bool -> Renderer -> IO()
playerTurn board aiAct renderer = do
    let currentTurn  = turn board
     -- prints Turn
    putStrLn $ "Turn: "  ++ if currentTurn == 0 then "White (top)" else "Black (below)"
    funcPrintBoard board

    -- choose and do a Move
    nBoard <- funcChooseMoveAndExecute board renderer
    let newBoard = nBoard

    -- check Winner
    checkIfGameOver newBoard (currentBoardResult newBoard) aiAct renderer

-- | Checks if the game is over or if its still running and
-- continues it if its still running otherwise it prints the result 
-- and ends the program
checkIfGameOver :: Board -> BoardResult -> Bool -> Renderer -> IO()
checkIfGameOver board Running aiAct renderer = loop board aiAct renderer
checkIfGameOver board CheckMate aiAct renderer = do 
    if (turn board) == 0 then  putStrLn "Black Wins" else putStrLn "White Wins"
checkIfGameOver board StaleMate aiAct renderer = do putStrLn "It is a draw"
checkIfGameOver board Draw aiAct renderer = do putStrLn "It is a draw"
checkIfGameOver board Check aiAct renderer = do
  putStrLn $ "Is Check: "  ++ if (turn board) == 0 then "White (top)"      else "Black (bottom)"
  (loop board aiAct renderer)

-- | Function which lets a player decide which move they want to play
funcChooseMoveAndExecute :: Board -> Renderer -> IO (Board)
funcChooseMoveAndExecute board renderer = do
    
    inputPosFrom <- funcChooseFromPosition board
    let posFrom = inputPosFrom
    let moves = allMoves board posFrom True

    drawHighlightedMoves moves renderer

    putStrLn "Do you want to move a different Figure ? 1 -- yes 0 -- no"
    qinput <- funcGetInput01
    let answer = qinput
    if answer == 1 
        then funcChooseMoveAndExecute board renderer
        else do
            putStrLn "Choose which Position you want to move to"
            inputPosTo <- funcGetinputPosition
            let posTo = inputPosTo
            if moves .&. (position2ULong posTo) == 0 
               then do
                    putStrLn "Bad Move. Try again ;/"
                    putStrLn ""
                    funcChooseMoveAndExecute board renderer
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





