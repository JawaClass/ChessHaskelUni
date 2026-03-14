
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE BinaryLiterals #-}

module Models where 

import Data.Word (Word64)

type ULong = Word64
type Depth = Int
type Turn = Int
type Position = (Int, Int)

-- | represents a Move with a "from Position" and a "to Position"
data Move = Move
          { from :: ULong
          , to :: ULong
          } deriving (Eq, Show)

-- | the following types a field can be
data Field = Pawn
           | Rook
           | Knight
           | Bishop
           | Queen
           | King 
           | Empty
           deriving (Eq, Show)

-- | the following states a chess game can be in
data BoardResult = Running
                 | CheckMate
                 | StaleMate
                 | Draw
                 | Check
                 deriving (Eq, Show)

-- | holds track of various states of a running chess game
data BoardStatus = BoardStatus
     { rule50Counter :: Int
     , wRightRookMoved :: Bool
     , wLeftRookMoved :: Bool
     , wKingMoved :: Bool
     , bRightRookMoved :: Bool
     , bLeftRookMoved :: Bool
     , bKingMoved :: Bool
      }

-- | represents a board at any time
data Board = Board
           { white :: Pieces
           , black :: Pieces
           , turn  ::  Int
           , states :: BoardStatus
           , prev :: Maybe Board  
           }
 
-- | represents the whole set of one players side of pieces
data Pieces = Pieces
            { pawn   :: ULong
            , rook   :: ULong
            , knight :: ULong
            , bishop :: ULong
            , queen  :: ULong
            , king   :: ULong
            }

