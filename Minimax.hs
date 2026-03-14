
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE BinaryLiterals #-}

module Minimax (doAiMove) where 

import Data.Bits

import Models
import Board
import ChessEvaluation


-- | Lets the Ai calculate the next move on the current board and executes the moves
-- returns the new board / state of the game
doAiMove :: Board  -- ^ current board / state of the chess game
         -> Board  -- ^ new board / state of the chess game
doAiMove board = chooseBestMove board 5 (turn board)

-- | Chooses the best next move by calculating all possible moves for the moving player
-- and then evaluating them with the minmax algorithm
-- if white is turning the move with the highest value is choosen 
-- and if black is turning the move with the lowest value is choosen
-- the depth value determines how many moves the minmax algorithm should look ahead
-- the return value is the new board of the game
chooseBestMove :: Board -> Int -> Int -> Board
chooseBestMove board depth turn | turn == 0 = snd(fst(foldl (fCompMove maxMove) ((-10000, board), depth) (getAllNewBoards board)))
chooseBestMove board depth turn | turn == 1 = snd(fst(foldl (fCompMove minMove) (((10000, board)), depth) (getAllNewBoards board)))

-- | Applies the minmax algorithm on a specific board and compares the result depending on the compare function 
-- if the result is deemed better, it replaces the old best result
-- returns a tupel of a tupel of the new highest value and the new board and the depth value if better
-- otherwise a tupel is returned of a tupel of the existing best value and existing board and the depth
fCompMove :: (Board -> Board -> Int -> Int -> (Int, Board)) -> ((Int, Board), Int) -> Board -> ((Int, Board), Int)
fCompMove cmp ((bestValue, bestBoard), depth) curBoard = ((cmp curBoard bestBoard (minmax curBoard depth) bestValue), depth)

-- | Compares which of two values is bigger and returns as a tupel the bigger value
-- and the related board
maxMove :: Board -> Board -> Int -> Int -> (Int, Board)
maxMove curBoard bestBoard curValue bestValue | curValue >= bestValue = (curValue, curBoard)
maxMove curBoard bestBoard curValue bestValue | curValue < bestValue = (bestValue, bestBoard)

-- | Compares which of two values is smaller and returns as a tupel the bigger value
-- and the related board
minMove :: Board -> Board -> Int -> Int -> (Int, Board)
minMove curBoard bestBoard curValue bestValue | curValue <= bestValue = (curValue, curBoard)
minMove curBoard bestBoard curValue bestValue | curValue > bestValue = (bestValue, bestBoard)

-- | Classic Min Max Algorithm to determine the values of the possible moves.
-- Calculates recursive the value of the board for x amount of moves ahead, where x is the depth value
-- and returns the biggest value if its whites turn or the smalles value if its blacks turn
minmax :: Board -> Int -> Int
minmax board depth = if (checkEnded (currentBoardResult board)) then evalBoard board else _minmax board depth (turn board) 

_minmax :: Board -> Int -> Int -> Int 
_minmax board depth turn | depth == 0 = evalBoard board
-- | White Turn
_minmax board depth turn | turn == 0 = fst (foldl (fCompValue Minimax.max) (-10000, depth) (getAllNewBoards board))
-- | Black Turn
_minmax board depth turn | turn == 1 = fst (foldl (fCompValue Minimax.min)  (10000, depth) (getAllNewBoards board))

-- | This function compares the current best value with a calculated value by the minmax function
-- of the current board. If depending on the compare function the value is better, its returned as tupel with the
-- depth otherwise the old best value is returned 
fCompValue :: (Int -> Int -> Int) -> (Int, Int) -> Board -> (Int, Int)
fCompValue cmp (bestValue, depth) curBoard = ((cmp (minmax curBoard (depth -1)) bestValue), depth)

max :: Int -> Int -> Int 
max a b | a >= b = a
max a b | a < b = b

min :: Int -> Int -> Int 
min a b | a <= b = a
min a b | a > b = b

checkEnded :: BoardResult -> Bool 
checkEnded Running = False
checkEnded Check = False
checkEnded otherwise = True

-- | Creates a list of all possible new states / boards of the chess game originating 
-- from the current state/ board of the game
getAllNewBoards :: Board -> [Board]
getAllNewBoards board = _getAllNewBoards board (getAllMovesForFigures board)

_getAllNewBoards :: Board -> [(Position, [Position])] -> [Board]
_getAllNewBoards board positionWmoves = [ x  | list <- positionWmoves, let start = fst list, goal <- snd list ,let x = makeMove start goal board]

-- | Creates a list consisting of tupels with the positions of all pieces of the moving player 
-- and a list of all positions a spezific piece can move to.
-- If a piece has no possible moves, it wont be included in the list. 
getAllMovesForFigures :: Board -> [(Position, [Position])]
getAllMovesForFigures board = _getAllMovesForFigures board (startPositionsFigur board)

_getAllMovesForFigures :: Board -> [Position] -> [(Position, [Position])]
_getAllMovesForFigures board positions = [(x , y) |x <- positions, let y = (bitBoardToPositions (allMoves board x True)), y /= []]

-- | Creates a list of the positions of all pieces for the player who is moving 
startPositionsFigur :: Board -> [Position]
startPositionsFigur (Board white black turn states prev) | turn == 0 = startPosPieces white
startPositionsFigur (Board white black turn states prev) | turn == 1 = startPosPieces black

-- | Calculates for all pieces from pieces the current position 
-- and returns these in a list
startPosPieces :: Pieces -> [Position]
startPosPieces (Pieces {pawn = pawn, rook = rook, knight = knight, bishop = bishop, queen = queen, king = king}) =  
    bitBoardToPositions pawn ++
    bitBoardToPositions rook ++
    bitBoardToPositions knight ++
    bitBoardToPositions bishop ++
    bitBoardToPositions queen ++
    bitBoardToPositions king 


-- | Calculates the positions of a spezific type of piece from their bitboard
-- represantation to a numeric represantation and returns these in a list
bitBoardToPositions :: ULong -> [Position]
bitBoardToPositions bitboard | bitboard == 0 = []
bitBoardToPositions bitboard = [(x , y) | let x = 0, let y = 0, testBit bitboard 0] ++ [ (x ,y) | index <- [1..63], let y = div index 8, let x = mod index 8, testBit bitboard index]



