{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE BinaryLiterals #-}

module ChessEvaluation (evalBoard) where 

import Data.Bits
import Models
import Board

-- | Evaluates a board/ state of a chess game by using piece square tables
-- and returns the numeric value of the player who is moving
-- for white is a higher value better and for black a lower
evalBoard :: Board -- ^ the board to evaluate
          -> Int   -- ^ the value of the game
evalBoard (Board white black turn states prev) = ((evalPieces wSquares) white) - ((evalPieces bSquares) black)

-- | Evaluates all the given Pieces of one side by looking their position up
-- in their related piece square table and adding up all the values
evalPieces :: (Field -> [Int]) -> Pieces -> Int
evalPieces fSquare (Pieces {pawn = pawn, rook = rook, knight = knight, bishop = bishop, queen = queen, king = king}) =
    valueForBitbmap pawn (fSquare Pawn) +
    valueForBitbmap knight (fSquare Knight) +
    valueForBitbmap bishop (fSquare Bishop) +
    valueForBitbmap rook (fSquare Rook) +
    valueForBitbmap queen (fSquare Queen) +
    valueForBitbmap king (fSquare King)

-- | Calculates the value for specific figuers
-- for this purpos it takes a bitmap of the positions of the figure and the fitting piece square table
-- and then returns the added up value
valueForBitbmap :: ULong -> [Int] -> Int 
valueForBitbmap figures squareMap | figures == 0 = 0
valueForBitbmap figures squareMap = foldl (+) 0 [ x | index <- [0..63], let x = squareMap!!index, testBit figures index]

-- | Function that return piece square tables to evalute chess positions for white
-- the values are from https://www.chessprogramming.org/Simplified_Evaluation_Function
wSquares :: Field -> [Int]
wSquares Pawn = wpawnSquares
wSquares Knight = wknightSquares
wSquares Bishop = wbishopSquares
wSquares Rook = wrookSquares
wSquares Queen = wqueenSquares
wSquares King = wkingSquares

wpawnSquares :: [Int]
wpawnSquares = 
    [ 0,  0,  0,  0,  0,  0,  0,  0
    ,50, 50, 50, 50, 50, 50, 50, 50
    ,10, 10, 20, 30, 30, 20, 10, 10
    , 5,  5, 10, 25, 25, 10,  5,  5
    , 0,  0,  0, 20, 20,  0,  0,  0
    , 5, -5,-10,  0,  0,-10, -5,  5
    , 5, 10, 10,-20,-20, 10, 10,  5
    , 0,  0,  0,  0,  0,  0,  0,  0]

wknightSquares :: [Int]
wknightSquares = 
    [-50,-40,-30,-30,-30,-30,-40,-50
    ,-40,-20,  0,  0,  0,  0,-20,-40
    ,-30,  0, 10, 15, 15, 10,  0,-30
    ,-30,  5, 15, 20, 20, 15,  5,-30
    ,-30,  0, 15, 20, 20, 15,  0,-30
    ,-30,  5, 10, 15, 15, 10,  5,-30
    ,-40,-20,  0,  5,  5,  0,-20,-40
    ,-50,-40,-30,-30,-30,-30,-40,-50]

wbishopSquares :: [Int]
wbishopSquares = 
    [-20,-10,-10,-10,-10,-10,-10,-20
    ,-10,  0,  0,  0,  0,  0,  0,-10
    ,-10,  0,  5, 10, 10,  5,  0,-10
    ,-10,  5,  5, 10, 10,  5,  5,-10
    ,-10,  0, 10, 10, 10, 10,  0,-10
    ,-10, 10, 10, 10, 10, 10, 10,-10
    ,-10,  5,  0,  0,  0,  0,  5,-10
    ,-20,-10,-10,-10,-10,-10,-10,-20]

wrookSquares :: [Int]
wrookSquares = 
    [ 0,  0,  0,  0,  0,  0,  0,  0
    , 5, 10, 10, 10, 10, 10, 10,  5
    ,-5,  0,  0,  0,  0,  0,  0, -5
    ,-5,  0,  0,  0,  0,  0,  0, -5
    ,-5,  0,  0,  0,  0,  0,  0, -5
    ,-5,  0,  0,  0,  0,  0,  0, -5
    ,-5,  0,  0,  0,  0,  0,  0, -5
    , 0,  0,  0,  5,  5,  0,  0,  0]

wqueenSquares :: [Int]
wqueenSquares = 
    [-20,-10,-10, -5, -5,-10,-10,-20
    ,-10,  0,  0,  0,  0,  0,  0,-10
    ,-10,  0,  5,  5,  5,  5,  0,-10
    , -5,  0,  5,  5,  5,  5,  0, -5
    ,  0,  0,  5,  5,  5,  5,  0, -5
    ,-10,  5,  5,  5,  5,  5,  0,-10
    ,-10,  0,  5,  0,  0,  0,  0,-10
    ,-20,-10,-10, -5, -5,-10,-10,-20]

wkingSquares :: [Int]
wkingSquares = 
    [-30,-40,-40,-50,-50,-40,-40,-30
    ,-30,-40,-40,-50,-50,-40,-40,-30
    ,-30,-40,-40,-50,-50,-40,-40,-30
    ,-30,-40,-40,-50,-50,-40,-40,-30
    ,-20,-30,-30,-40,-40,-30,-30,-20
    ,-10,-20,-20,-20,-20,-20,-20,-10
    , 20, 20,  0,  0,  0,  0, 20, 20
    , 20, 30, 10,  0,  0, 10, 30, 20]

-- | Functions that return piece square tables for black pieces
bSquares :: Field -> [Int]
bSquares Pawn = map fMirror wpawnSquares
bSquares Knight = map fMirror wknightSquares
bSquares Bishop = map fMirror wbishopSquares
bSquares Rook = map fMirror wrookSquares
bSquares Queen = map fMirror wqueenSquares
bSquares King = map fMirror wkingSquares

-- | Takes a number and returns the mirrored value
fMirror:: Int -> Int
fMirror a = (-1)*a
