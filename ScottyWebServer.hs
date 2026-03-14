{-# LANGUAGE OverloadedStrings #-}


module ScottyWebServer where

import qualified Data.Text.Lazy as T
import Models
import Web.Scotty


emptyBoard :: String
emptyBoard =  mconcat $ replicate 8 (divField 0)

--string2Text :: String -> Text
--string2Text s = pack s

scottyServer :: IO ()
scottyServer =
  
  scotty 3000 $
    get "/" $
      html $ text
      --"<h1>Shortener</h1>"
  where text = T.pack outer
        board = concat [ board64, styles ]
        outer = "<div class=\"outer\">" ++ board ++ "</div>"

-- T.pack  (divField 0)

makeHtmlOfBoard :: Board ->  String
makeHtmlOfBoard board = ""

getString :: String 
getString = "HALLO WELT"


-- concant ["A", "B", "C"]  | "ABC"
-- replicate 3 4 [4,4,4]

--divField :: Int -> String
--divField rank = "<div>" ++ (show rank) ++ "</div>"

img = "<img src=\"https://upload.wikimedia.org/wikipedia/commons/thumb/f/f0/Chess_kdt45.svg/500px-Chess_kdt45.svg.png\"></img>"

divField rank = "<div class=\"field " ++ color ++"\" >" ++ img ++ "</div>"
          where isEvenRow = mod (div rank 8) 2
                color = if
                (mod (rank) 2 == 0 && isEvenRow == 0) || (mod (rank) 2 == 1 && isEvenRow == 1)
                then "black"
                else "white"

board64 = concat $ map (\x -> x) [ divField i | i <- [0..63] ]

styles = concat [divFieldStyle, divOuterStyle, bgBlack]

bgBlack = "<style> .black { \n\ 
                \ background-color: #111111; \n\
                \ } \n\ 
                \ </style>"

bgWhite = "<style> .white { \n\ 
                \ background-color: #EEEEEE; \n\
                \ } \n\ 
                \ </style>"

divFieldStyle = "<style> .field { \n\ 
                \ height: 100px; \n\ 
                \ width: 100px; \n\ 
                \ float: left; \n\ 
                \ display: flex; \n\
                \ color: #FF0000; \n\
                \ justify-content: center; \n\
                \ text-align: center; \n\
                \ } \n\ 
                \ </style>"

divOuterStyle = "<style> .outer { \n\ 
                \ height: 800px; \n\ 
                \ width: 800px; \n\ 
                \ border: 10px solid #FF00FF; \n\ 
                \ float: left; \n\ 
                \ } \n\ 
                \ </style>"