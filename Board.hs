
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE BinaryLiterals #-}

module Board where 

import Data.Bits (bit, (.&.), (.|.), shift, complement, zeroBits, testBit, countLeadingZeros, countTrailingZeros)
import Debug.Trace

import Models
import Helper


debug = flip trace

------------------
--
-- Board
--
------------------


-- | returns same board with switched turn
switchTurn :: Board -> Board
switchTurn board = board { turn = mod ((turn board)+1) 2 }

-- | calculates current state the game is in
currentBoardResult :: Board -> BoardResult
currentBoardResult board = status
  where
    bitboardLegalMoves = allMoves4Side board True
    _isDraw = rule50Counter (states board) == 50
    _isCheck = isKingInCheck board
    _isStaleMate = _isCheck == False && bitboardLegalMoves == 0
    _isCheckMate = _isCheck == True  && bitboardLegalMoves == 0
    status = if _isCheckMate
             then CheckMate
             else if _isStaleMate
             then StaleMate
             else if _isDraw
             then Draw 
             else if _isCheck
             then Check 
             else Running
      
-- | simulates every single possible move from enemey.
--   if after any move results in that our own king is
--   in chess we return True
--   (if any move (variable bitboard) intersects with kings bitboard (kingBitboard) thats the case)
--   otherwise we return False
isKingInCheck :: Board -> Bool
isKingInCheck board = (bitboard .&. kingBitboard) == kingBitboard
  where
    currentTurn = (turn board) 
    friends = if currentTurn == 0
              then (white board)
              else (black board) 
    enemies = if currentTurn == 0
              then (black board)
              else (white board)
    pieces = combinePieces2ULong enemies
    kingBitboard = (king friends)
    filterMoves = False
    bitboard = allMoves4Side (switchTurn board) filterMoves

-- | called at end of makeMove when a pawn is about to promote
-- for now simply replace pawn always to queen for ease 
_makePawnPromotion :: Position -> Position -> Board -> Board

-- | pawn promotion for white 
_makePawnPromotion (x1,6) (x2,7) board = board { white = newWhite }
  where
    whitePieces = white board
    whitePawns = pawn whitePieces
    newPawns = whitePawns .&. (complement $ position2ULong (x2,7))        
    whiteQueens = queen whitePieces
    newQueens = whiteQueens .|. (position2ULong (x2,7))
    newWhite = whitePieces { queen = newQueens }

-- | pawn promotion for black 
_makePawnPromotion (x1,1) (x2,0) board = board { black = newBlack }
  where 
    blackPieces = black board
    blackPawns = pawn blackPieces
    newPawns = blackPawns .&. (complement $ position2ULong (x2,0))        
    blackQueens = queen blackPieces
    newQueens = blackQueens .|. (position2ULong (x2,0))
    newBlack = blackPieces { queen = newQueens }

-- | no pawn promotion. simply return board
_makePawnPromotion _ _ board = board

-- |called at end of makeMove when a castling has been chosen
_makeCastling :: Board -> Position -> Position -> Board

-- | white castling left
_makeCastling board (4,0) (0,0) = newBoard
  where
    newKing = 0b00000000_00000000_00000000_00000000_00000000_00000000_00000000_00000100
    newRook =  (rook $ white board) .&. (complement $ position2ULong (0,0))
           .|. 0b00000000_00000000_00000000_00000000_00000000_00000000_00000000_00001000
    newWhite = (white board) { king = newKing } { rook = newRook }
    newBoard = board { white = newWhite }

-- | white castling right
_makeCastling board (4,0) (7,0) = newBoard
  where
    newKing = 0b00000000_00000000_00000000_00000000_00000000_00000000_00000000_01000000
    newRook =  (rook $ white board) .&. (complement $ position2ULong (7,0))
           .|. 0b00000000_00000000_00000000_00000000_00000000_00000000_00000000_00100000
    newWhite = (white board) { king = newKing } { rook = newRook }
    newBoard = board { white = newWhite }

-- | black castling left
_makeCastling board (4,7) (0,7) = newBoard
  where
    newKing = 0b00000100_00000000_00000000_00000000_00000000_00000000_00000000_00000000
    newRook =  (rook $ black board) .&. (complement $ position2ULong (0,7))
           .|. 0b00001000_00000000_00000000_00000000_00000000_00000000_00000000_00000000
    newBlack = (black board) { king = newKing } { rook = newRook }
    newBoard = board { black = newBlack }

-- | black castling right
_makeCastling board (4,7) (7,7) = newBoard
  where
    newKing = 0b01000000_00000000_00000000_00000000_00000000_00000000_00000000_00000000
    newRook =  (rook $ black board) .&. (complement $ position2ULong (7,7))
           .|. 0b00100000_00000000_00000000_00000000_00000000_00000000_00000000_00000000
    newBlack = (black board) { king = newKing } { rook = newRook }
    newBoard = board { black = newBlack }

-- | no castling
_makeCastling board _ _ = board

-- | returns a new Board by applying the given move to the given board
makeMove :: Position -> Position -> Board -> Board
makeMove from to (Board white black turn states prev) = newBoard
  where
    x = fst from
    y = snd from
    rank = x + (shift y 3)
    current = shift 0b1 rank
    friends = if turn == 0 then white else black 
    enemies = if turn == 0 then black else white
    x_to = fst to
    y_to = snd to
    rank_to = x_to + (shift y_to 3) :: Int
    target = shift 0b1 rank_to
    pieceType = lookupFieldFromPos friends rank
    oldRule50Counter = (rule50Counter states)
    isStrike = current .&. (combinePieces2ULong enemies) == current
    isPawn = pieceType == Pawn
    isCastling = pieceType == King && (lookupFieldFromPos friends rank_to) == Rook
    newPrev = Just $ Board white black turn states prev
    newTurn = mod (turn + 1) 2
    newFriends = Pieces (((pawn friends)   .&. complement current) .|. (if pieceType == Pawn
                                                                        then target
                                                                        else 0))
                        (((rook friends)   .&. complement current) .|. (if pieceType == Rook   
                                                                        then target
                                                                        else 0))    
                        (((knight friends) .&. complement current) .|. (if pieceType == Knight
                                                                        then target
                                                                        else 0))
                        (((bishop friends) .&. complement current) .|. (if pieceType == Bishop
                                                                        then target
                                                                        else 0))
                        (((queen friends)  .&. complement current) .|. (if pieceType == Queen
                                                                        then target
                                                                        else 0))
                        (((king friends)   .&. complement current) .|. (if pieceType == King
                                                                        then target
                                                                        else 0))

    newEnemies = Pieces ((pawn enemies)   .&. complement target)
                        ((rook enemies)   .&. complement target)
                        ((knight enemies) .&. complement target)
                        ((bishop enemies) .&. complement target)
                        ((queen enemies)  .&. complement target)
                        ((king enemies)   .&. complement target)
         
    newWhite = if turn == 0 then newFriends else newEnemies
    newBlack = if turn == 0 then newEnemies else newFriends

    newRule50Counter = if isPawn || isStrike then 0 else oldRule50Counter + 1
    newStates = states { rule50Counter = newRule50Counter }
                       { wRightRookMoved = turn == 0 && rank == 0 }
                       { wLeftRookMoved = turn == 0 && rank == 7 }
                       { wKingMoved = turn == 0 && rank == 3 }
                       { bRightRookMoved = turn == 1 && rank == 56 }
                       { bLeftRookMoved = turn == 1 && rank == 63 }
                       { bKingMoved = turn == 1 && rank == 59 }
         
    tmpBoard = (Board newWhite newBlack newTurn newStates newPrev)
    newBoard = if pieceType == Pawn
               then _makePawnPromotion from to tmpBoard
               else
               if isCastling
               then _makeCastling tmpBoard from to
               else tmpBoard

------------------
--
-- allMoves
--
------------------
                                         
-- | returns the filtered down version of a moves Bitboard by removing those moves that result in
-- | a) own king is in check
filterValidMovesByCheck :: Board -> Position -> ULong -> Int -> ULong 
filterValidMovesByCheck board from moves rank
    | rank == 63 = newMoves
    | otherwise = filterValidMovesByCheck board from newMoves newRank
  where
    current = shift 0b1 rank
    x = mod rank 8
    y = div rank 8
    to = (x,y) 
    isMove = current .&. moves /= 0
    movedBoard =  if isMove then (switchTurn $ makeMove from to board) else board
    moveResultsInCheck = if isMove then isKingInCheck $ movedBoard else False 
    newMoves = if moveResultsInCheck then (moves .&. (complement current)) else moves
    newRank = rank + 1  

-- | returns Bitboard of all moves by calling the private function
allMoves4Side :: Board -> Bool -> ULong
allMoves4Side board filterMoves = _allMoves4Side board friends filterMoves 0 0
  where
    currentTurn = (turn board)
    friends = combinePieces2ULong $ if currentTurn == 0
                                    then white board
                                    else black board

-- | returns Bitboard of all moves recursively                      
_allMoves4Side :: Board -> ULong -> Bool -> ULong -> Int -> ULong
_allMoves4Side board pieces filterMoves result rank
    | pieces == 0 = result
    | otherwise = _allMoves4Side board newPieces filterMoves newResult newRank
  where
    current = shift 0b1 rank
    x = mod rank 8
    y = div rank  8
    position = (x,y)
    isPiece = pieces .&. current == current
    newPieces = (pieces .&. complement current)
    moves = (if isPiece then (allMoves board position filterMoves) else 0)
    newResult = result .|. moves
    newRank = rank + 1

-- | King [extra function to reduce duplicate code]
_allMoves4King friends enemies King position turn states = bitboard 
  where
    x = fst position
    y = snd position
    current = shift 0b1 (x + (shift y 3))
    bitboard = (_allMoves friends enemies Queen position turn states)
            .&. 
            ((shift current    1) 
            .|. (shift current (-1))
            .|. (shift current    8) 
            .|. (shift current (-8))
            .|. (shift current    7)
            .|. (shift current (-7))
            .|. (shift current    9)
            .|. (shift current (-9)))
                                          
-- | returns all moves for a given board and positions as bitboard
--   if theird argument is True, we filter the found moves further
--   otherwise we return also moves than result in own kings check
allMoves :: Board -> Position -> Bool -> ULong
allMoves board from filterMoves = legalMoves
  where
    currentTurn = (turn board) 
    friends = if currentTurn == 0
              then (white board)
              else (black board) 
    enemies = if currentTurn == 0
              then (black board)
              else (white board)
    x = fst from
    y = snd from
    rank = (shift y 3) + x
    pieceType = lookupFieldFromPos friends rank
    boardStates = states board
    moves = _allMoves friends enemies pieceType from currentTurn boardStates
    legalMoves = if filterMoves
                 then (filterValidMovesByCheck board from moves 0)
                 else moves
 
-- | private function for allMoves 
_allMoves :: Pieces -> Pieces -> Field -> Position -> Int -> BoardStatus -> ULong

-- | all Moves was called on an Empty field
--   throwing error
--   should not happen
_allMoves _ _ Empty _ _ _ = 0

-- | all moves for Pawn [turn=0]
_allMoves friends enemies Pawn position 0 states = bitboard
  where
    x = fst position
    y = snd position
    current = shift 0b1 (x + (shift y 3))      
    maybeMove1 = (shift current 8)
              .&. (complement $ combinePieces2ULong enemies)                                                  
    maybeMove2 = (if (current .&. 0b1111111100000000) > 0
                  then (shift current 16)
                  else 0)
               .&. (complement $ combinePieces2ULong enemies)         
    maybeStrikeMoves = (combinePieces2ULong enemies)
                     .&. ((shift current 7) .|. shift current 9) 
    bitboard = (maybeMove1 .|. maybeMove2 .|. maybeStrikeMoves)
             .&. (complement $ combinePieces2ULong friends)

-- | all moves for Pawn [turn=1]
_allMoves friends enemies Pawn position 1 states = bitboard
  where
    x = fst position
    y = snd position
    current = shift 0b1 (x + (shift y 3))   
    maybeMove1 = (shift current (-8)) .&. (complement $ combinePieces2ULong enemies)                                                      
    maybeMove2 = (if (current .&. (shift 0b11111111 48)) > 0
                  then (shift current (-16))
                  else 0)
               .&. (complement $ combinePieces2ULong enemies)       
    maybeStrikeMoves = (combinePieces2ULong enemies)
                     .&. ((shift current (-7)) .|. shift current (-9))
    bitboard = (maybeMove1 .|. maybeMove2 .|. maybeStrikeMoves)
            .&. (complement $ combinePieces2ULong friends)

-- | all moves for Rook
_allMoves friends enemies Rook position turn states = bitboard
  where
    x = fst position
    y = snd position
    rank = x + (shift y 3)
    current = shift 0b1 rank
    bitboardFriends = combinePieces2ULong friends
    bitboardEnemies = combinePieces2ULong enemies
    bitBoardAll = bitboardFriends .|. bitboardEnemies

    down = takeWhile (\x -> (((shift current x) .&. bitBoardAll == 0)      ||
                             ((shift current x) .&. bitboardEnemies /= 0)) &&
                             ((shift current (x-8)) .&. bitboardEnemies == 0))
                             (take (7 - y) [8,16,24,32,40,48,56,64]) 

    up = takeWhile (\x -> (((shift current x) .&. bitBoardAll == 0)      ||
                          ((shift current x) .&. bitboardEnemies /= 0))  &&
                          ((shift current (x+8)) .&. bitboardEnemies == 0))
                          (take y [-8,-16,-24,-32,-40,-48,-56,-64])
            
    left = takeWhile (\x -> (((shift current x) .&. bitBoardAll == 0)      ||
                            ((shift current x) .&. bitboardEnemies /= 0))  &&
                            ((shift current (x+1)) .&. bitboardEnemies == 0))
                            (take x [-1,-2,-3,-4,-5,-6,-7,-8])

    right = takeWhile (\x-> (((shift current x) .&. bitBoardAll == 0)      ||
                            ((shift current x) .&. bitboardEnemies /= 0))  &&
                            ((shift current (x-1)) .&. bitboardEnemies == 0))
                            (take (7 - x) [1,2,3,4,5,6,7,8])

    moves = left ++ right ++ up ++ down
    bitboard = foldl (.|.) 0 (map (shift current) moves)

-- | all moves for Bishop
_allMoves friends enemies Bishop position turn states = bitboard
  where
    x = fst position
    y = snd position
    current = shift 0b1 (x + (shift y 3))
    bitboardFriends = combinePieces2ULong friends
    bitboardEnemies = combinePieces2ULong enemies
    bitBoardAll = bitboardFriends .|. bitboardEnemies

    leftLower = takeWhile (\x -> (((shift current x) .&. bitBoardAll == 0)    ||
                                 ((shift current x) .&. bitboardEnemies /= 0)) &&
                                 ((shift current (x-7)) .&. bitboardEnemies == 0))
                                 (take (min x (7 - y)) [7,15-1,23-2,31-3,39-4,47-5,55-6,63-7]) 
            
    rightLower = takeWhile (\x -> (((shift current x) .&. bitBoardAll == 0) ||
                                  ((shift current x) .&. bitboardEnemies /= 0)) &&
                                  ((shift current (x-9)) .&. bitboardEnemies == 0))
                                  (take (min (7 - x) (7 - y)) [9,17+1,25+2,33+3,41+4,49+5,57+6,65+7])

    leftUpper = takeWhile (\x -> (((shift current x) .&. bitBoardAll == 0)    ||
                                 ((shift current x) .&. bitboardEnemies /= 0)) &&
                                 ((shift current (x+9)) .&. bitboardEnemies == 0))
                                 (take (min x y) [-9,-17-1,-25-2,-33-3,-41-4,-49-5,-57-6,-65-7])

    rightUpper = takeWhile (\x -> (((shift current x) .&. bitBoardAll == 0)    ||
                                  ((shift current x) .&. bitboardEnemies /= 0)) &&
                                  ((shift current (x+7)) .&. bitboardEnemies == 0))
                                  (take (min (7-x) y) [-7,-15+1,-23+2,-31+3,-39+4,-47+5,-55+6,-63+7])

    moves = leftLower ++ rightLower ++ leftUpper ++ rightUpper
    bitboard = foldl (.|.) 0 (map (shift current) moves)

-- | all moves for Queen
_allMoves friends enemies Queen position turn states = bitboard
  where
    bitboard = (_allMoves friends enemies Rook position turn states)
             .|. (_allMoves friends enemies Bishop position turn states)

-- | all moves for King white
_allMoves friends enemies King position 0 states = bitboard
                                                 .|. moveLeftCastling
                                                 .|. moveRightCastling
  where
    bitboard = _allMoves4King friends enemies King position 0 states
    -- check for additionl castling moves   
    allPieces = (combinePieces2ULong friends) .|. (combinePieces2ULong enemies)
    kingHasNotBeenMoved = not (wKingMoved states)
    leftRookHasNotBeenMoved = not (wLeftRookMoved states) 
    rightRookHasNotBeenMoved = not (wRightRookMoved states)
    leftCastlingPossible  = allPieces .&. 0b00001110 == 0 
                          && kingHasNotBeenMoved
                          && leftRookHasNotBeenMoved
    rightCastlingPossible = allPieces .&. 0b01100000 == 0
                         && kingHasNotBeenMoved
                         && rightRookHasNotBeenMoved
    moveLeftCastling = if leftCastlingPossible
                       then 0b00000001
                       else 0
    moveRightCastling = if rightCastlingPossible
                        then 0b10000000
                        else 0

-- | all moves for King black
_allMoves friends enemies King position 1 states = bitboard
                                                 .|. moveLeftCastling
                                                 .|. moveRightCastling
  where
    bitboard = _allMoves4King friends enemies King position 1 states 
    -- check for additionl castling moves   
    allPieces = (combinePieces2ULong friends) .|. (combinePieces2ULong enemies) 
    kingHasNotBeenMoved = not (bKingMoved states)
    leftRookHasNotBeenMoved = not (bLeftRookMoved states)
    rightRookHasNotBeenMoved = not (bRightRookMoved states)
    leftCastlingPossible  = allPieces .&. (shift 0b00001110 56) == 0
                          && kingHasNotBeenMoved
                          && leftRookHasNotBeenMoved
    rightCastlingPossible = allPieces .&. (shift 0b01100000 56) == 0
                          && kingHasNotBeenMoved
                          && rightRookHasNotBeenMoved
    moveLeftCastling = if leftCastlingPossible
                       then (shift 0b00000001 56)
                       else 0
    moveRightCastling = if rightCastlingPossible
                        then (shift 0b10000000 56)
                        else 0

-- | all moves for Knight
_allMoves friends enemies Knight position turn states = bitboard
  where
    x = fst position
    y = snd position
    rank = x + (shift y 3)
    current = shift 0b1 rank
    inside4col  = 0b00111100_00111100_00111100_00111100_00111100_00111100_00111100_00111100 :: ULong
    right1stCol = 0b10000000_10000000_10000000_10000000_10000000_10000000_10000000_10000000 :: ULong
    right2ndCol = 0b01000000_01000000_01000000_01000000_01000000_01000000_01000000_01000000 :: ULong
    left1stCol  = 0b00000001_00000001_00000001_00000001_00000001_00000001_00000001_00000001 :: ULong
    left2ndCol  = 0b00000010_00000010_00000010_00000010_00000010_00000010_00000010_00000010 :: ULong
    moves = if testBit inside4col rank     
            then [17,10,6,15,-17,-10,-6,-15] 
            else
            if testBit left1stCol rank
            then [17,10,-6,-15]
            else
            if testBit left2ndCol rank
            then [17,10,-6,-15,15,-17]
            else
            if testBit right1stCol rank
            then [15,6,-10,-17]
            else
            if testBit right2ndCol rank
            then [15,6,-10,-17,17,-15]
            else (error "cannot happen. if it happens to you you are just unlucky")
    bitboard = foldl (.|.) 0 (map (shift current) moves)
            .&. (complement $ combinePieces2ULong friends)
