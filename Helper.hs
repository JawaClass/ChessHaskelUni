{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE BinaryLiterals #-}

module Helper where 

import Data.Bits (bit, (.&.), (.|.), shift, complement, zeroBits, testBit, countLeadingZeros, countTrailingZeros)
--import Data.List.Split
import Data.List

import Models


-- | combines all the 6 ULongs to a single ULong representing all pieces within that ULong
combinePieces2ULong :: Pieces -> ULong
combinePieces2ULong (Pieces pawn rook knight bishop queen king) =  pawn
                                                               .|. rook
                                                               .|. knight
                                                               .|. bishop
                                                               .|. queen
                                                               .|. king

-- | return Field type for given Pieces and Position
lookupFieldFromPos :: Pieces -> Int -> Field   
lookupFieldFromPos (Pieces pawn rook knight bishop queen king) rank
    | testBit pawn rank = Pawn  
    | testBit rook rank = Rook
    | testBit knight rank = Knight
    | testBit bishop rank = Bishop
    | testBit queen rank = Queen
    | testBit king rank = King
    | otherwise = Empty

-- | for given bitboard returns the ranks
bitboard2ranks :: ULong -> [Int]
bitboard2ranks bitboard = filter (\x -> x /= -1)
                          [if (bit i) .&. bitboard /= 0
                           then i
                           else -1 | i <- [0..63]]

-- | for given ranks return the positions
ranks2Positions :: [Int] -> [Position]
ranks2Positions ranks = map rank2Position ranks

-- | for given rank (0..63) return the Position (x,y)                  
rank2Position :: Int -> Position
rank2Position rank = (x,y)
  where
    x = mod rank 8 
    y = div rank 8 

-- | for given positions return the bitboard
position2ULong :: Position -> ULong
position2ULong p = current
  where
    rank = position2rank p
    current = shift 0b1 rank

-- | for given positions return the rank
position2rank :: Position -> Int
position2rank p = rank
  where
    x = fst p
    y = snd p
    rank = x + (shift y 3)


----------------------------------------------------------------------------------------

-- | replaces element at given index in list with given character
pieces2repr :: ULong -> [String] -> String -> Int -> [String]
pieces2repr pieces retValue repr (-1) = retValue
pieces2repr pieces retValue repr  i = if (bit i) .&. pieces == 0
                                      then pieces2repr pieces retValue repr (i-1)
                                      else pieces2repr
                                           pieces
                                           (replaceElementInList retValue repr i 0)
                                           repr
                                           (i-1)

-- | replaces an element in given list
replaceElementInList :: [a] -> a -> Int -> Int -> [a]
replaceElementInList (x:xs) new index i 
    | index == i = new : xs
    | otherwise  = x : (replaceElementInList xs new index (i+1)) 

-- | prints the 64 element long board
print64BoardRepr :: [String] -> IO ()
print64BoardRepr (x:xs)
    | (mod (length (x:xs)) 8 == 0) = (putStrLn "")
                                  >> ((putStr (x ++ " "))
                                  >> (print64BoardRepr xs))
print64BoardRepr [] = putStrLn ""
print64BoardRepr (x:xs)
    | otherwise = (putStr (x ++ " "))
               >> (print64BoardRepr xs)
