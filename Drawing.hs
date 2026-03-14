{-# LANGUAGE OverloadedStrings #-}
module Drawing where

import Foreign.C (CInt)
import SDL
import Data.Word (Word32, Word8)
import Linear (V4(..))
import Data.Maybe

import Models
import Helper

-- | color highlight
colorHighlight :: V4 Word8
colorHighlight = V4 0 255 0 0

-- | color red
colorRed :: V4 Word8
colorRed = V4 255 0 0 255

-- | color blue
colorBlue :: V4 Word8
colorBlue = V4 0 0 255 255

-- | color green
colorGreen :: V4 Word8
colorGreen = V4 0 255 0 255

-- | color white
colorWhite :: V4 Word8
colorWhite = V4 255 255 255 255

-- | color black
colorBlack :: V4 Word8
colorBlack = V4 0 0 0 255

-- | returns real x and y coordiantes for SDL for given position
position2coord :: Position -> (CInt,CInt)
position2coord pos = (offset + x * w, offset + y * w)
  where
    x = fromIntegral (fst pos) :: CInt
    y = fromIntegral (snd pos) :: CInt
    offset = 100
    w = 100
    h = 100

-- | returns a SDL2 Rectangle for given x,y and w,h
mkRect :: t -> t -> t -> t -> Rectangle t
mkRect x y w h = Rectangle o s
  where
    o = P (V2 x y)
    s = V2 w h

-- | draws the chessboard an chess pieces
drawBoard :: Board -> Renderer -> IO ()
drawBoard board renderer = do
    clear renderer
    drawBoardBackground renderer
    drawPieces renderer (white board) colorBlue
    drawPieces renderer (black board) colorRed
    present renderer

-- | recursive functions to draw highlighted rectangle infront of board
--   to indicate possible moves
_drawHighlightedMoves :: [Position] -> Renderer -> IO ()
_drawHighlightedMoves [] renderer = present renderer
_drawHighlightedMoves (p:rest) renderer = do
    let x = fromIntegral (100 + ((fst p)+1) * 100 - 50) :: CInt
    let y = fromIntegral (100 + ((snd p)+1) * 100 - 50) :: CInt
    rendererDrawColor renderer $= colorHighlight
    fillRect renderer (Just $ mkRect x y 10 10)
    _drawHighlightedMoves rest renderer

-- | functions to draw highlighted rectangle infront of board
--   to indicate possible moves
drawHighlightedMoves :: ULong -> Renderer -> IO ()
drawHighlightedMoves movesBitbaord renderer = do
    let positions = ranks2Positions $ bitboard2ranks movesBitbaord
    _drawHighlightedMoves positions renderer

-- | given a SDL2 renderer, pieces and a color draw them on the screen 
drawPieces :: Renderer -> Pieces -> V4 Word8 -> IO ()
drawPieces renderer pieces color = do
    _drawPieces drawPawn renderer  (ranks2Positions $ bitboard2ranks (pawn pieces)) color
    _drawPieces drawRook renderer  (ranks2Positions $ bitboard2ranks (rook pieces)) color
    _drawPieces drawKnight renderer  (ranks2Positions $ bitboard2ranks (knight pieces)) color
    _drawPieces drawBishop renderer  (ranks2Positions $ bitboard2ranks (bishop pieces)) color
    _drawPieces drawQueen renderer  (ranks2Positions $ bitboard2ranks (queen pieces)) color
    _drawPieces drawKing renderer  (ranks2Positions $ bitboard2ranks (king pieces))  color

-- | given a drawing function, a SDL2 renderer, positions and a color draw them on the screen                   
_drawPieces :: (Renderer -> V4 Word8 -> Position -> IO ()) -> Renderer -> [Position] -> V4 Word8 -> IO ()
_drawPieces f renderer [] color = putStr ""
_drawPieces f renderer (x:xs) color = do
    f renderer color x
    _drawPieces f renderer xs color

-- | given a SDL2 renderer, color and a position draw a Rook
drawRook :: Renderer -> V4 Word8 -> Position -> IO ()
drawRook renderer color pos = do
    rendererDrawColor renderer $= color
    let coord = position2coord pos
    let w = 70
    let h = 70
    let x = fst coord + 15
    let y = snd coord + 15 + 30
    let bottom = mkRect x (y+10) w (h-40)
    let topLeft = mkRect (x) (y-30) 10 30
    let topRight = mkRect (x+70-10) (y-30) 10 30
    let topMiddle = mkRect (x+30) (y-30) 10 30
    fillRect renderer (Just bottom)
    fillRect renderer (Just topLeft)
    fillRect renderer (Just topRight)
    fillRect renderer (Just topMiddle)

-- | given a SDL2 renderer, color and a position draw a Pawn
drawPawn :: Renderer -> V4 Word8 -> Position -> IO ()
drawPawn renderer color pos = do
    rendererDrawColor renderer $= color
    let coord = position2coord pos
    let w = 70
    let h = 70
    let x = fst coord + 15
    let y = snd coord + 15    
    fillRect renderer (Just $ mkRect (x+20) (y) (30) 30)
    fillRect renderer (Just $ mkRect (x+5) (y+30) (w-10) 30)
    fillRect renderer (Just $ mkRect (x)   (y+60) (w)    10)

-- | given a SDL2 renderer, color and a position draw a Bishop
drawBishop :: Renderer -> V4 Word8 -> Position -> IO ()
drawBishop renderer color pos = do
    rendererDrawColor renderer $= color
    let coord = position2coord pos
    let w = 70
    let h = 70
    let x = fst coord + 15
    let y = snd coord + 15 
    fillRect renderer (Just $ mkRect (x+25) (y) (20) 70)
    fillRect renderer (Just $ mkRect (x+10) (y+60) (50) 10)

-- | given a SDL2 renderer, color and a position draw a King
drawKing :: Renderer -> V4 Word8 -> Position -> IO ()
drawKing renderer color pos = do
    rendererDrawColor renderer $= color
    let coord = position2coord pos
    let w = 70
    let h = 70
    let x = fst coord + 15
    let y = snd coord + 15 
    fillRect renderer (Just $ mkRect (x) (y+25) (70) 10)
    fillRect renderer (Just $ mkRect (x+30) (y) (10) 70)
    fillRect renderer (Just $ mkRect (x+15) (y+55) (40) 15)

-- | given a SDL2 renderer, color and a position draw a Queen
drawQueen :: Renderer -> V4 Word8 -> Position -> IO ()
drawQueen renderer color pos = do
    rendererDrawColor renderer $= color
    let coord = position2coord pos
    let w = 70
    let h = 70
    let x = fst coord + 15
    let y = snd coord + 15 + 30
    let bottom = mkRect (x+5) y (w-10) (h-30)
    let topLeft = mkRect (x) (y-30) 15 30
    let topRight = mkRect (x+70-15) (y-30) 15 30
    let topMiddle = mkRect (x+30) (y-30) 15 30
    fillRect renderer (Just bottom)
    fillRect renderer (Just topLeft)
    fillRect renderer (Just topRight)
    fillRect renderer (Just topMiddle)

-- | given a SDL2 renderer, color and a position draw a Knight
drawKnight :: Renderer -> V4 Word8 -> Position -> IO ()
drawKnight renderer color pos = do
    rendererDrawColor renderer $= color
    let coord = position2coord pos
    let w = 70
    let h = 70
    let x = fst coord + 15
    let y = snd coord + 15
    fillRect renderer (Just $ mkRect (x) (y+60) (70) 10)
    fillRect renderer (Just $ mkRect (x+30) (y) (10) 70)
    fillRect renderer (Just $ mkRect (x+10) (y) (20) 30)

-- | given a SDL2 renderer, draw the 64 fields chessboard 
drawBoardBackground :: Renderer -> IO ()
drawBoardBackground renderer = do
    let colorBackground = V4 100 0 40 255
    rendererDrawColor renderer $= colorBackground
    let rect = mkRect 0 0 1000 1000
    fillRect renderer (Just rect)
    _drawBoardBackground renderer 0 0

-- | given a SDL2 renderer, x and y draw the field in its calculated color
_drawBoardBackground :: Renderer -> CInt -> CInt -> IO ()
_drawBoardBackground renderer 0 8 = putStr ""
_drawBoardBackground renderer x y = do
    let rect = mkRect (100+x*100) (100+y*100) 100 100
    let color = if (mod x 2 == 0 && mod y 2 == 0)
              || (mod x 2 == 1 && mod y 2 == 1)
              then colorBlack
              else colorWhite
    rendererDrawColor renderer $= color
    fillRect renderer (Just rect)
    let newX = if x == 7 then 0 else x+1
    let newY = if x == 7 then y+1 else y
    _drawBoardBackground renderer newX newY
