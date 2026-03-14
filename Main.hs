{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE BinaryLiterals #-}

module Main where

import ConsoleUserInterfaceSDL (runCliSDL)
import ConsoleUserInterface (runCli)

main :: IO ()
main = do
    runCliSDL
    --runCli