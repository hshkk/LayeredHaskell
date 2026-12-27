{- |
Module      : Main
Description : The @LayeredHaskell@ executable.
Copyright   : (c) Hangil Kim, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
                  Kairon Johnson, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental
-}
{-# LANGUAGE OverloadedStrings #-}
module Main where

import Data.Version       (showVersion)
import System.Environment (getArgs)
import System.Exit        (die)

import qualified Data.Text.IO as Text (readFile)

import LH.Control.Partial   (Partial (..), triage)
import LH.Data.Error        (reportError)
import LH.Feature.Parser    (parseProgram)
import LH.Text.Parser.Error (laterError)

import qualified LH.Feature.Upp.Parser as Upp (parseProgram)

import qualified Paths_LayeredHaskell  as LH  (version)

-- | Currently takes a single filepath, parses it, and prints out the AST.
main :: IO ()
main = do
    files <- getArgs
    case files of
        [file] -> do
            src <- Text.readFile file
            case triage laterError (parseProgram src) (Upp.parseProgram src) of
                Okay ast   -> print ast
                Fail _ err -> reportError file src err >> die ""
        _ -> die "1 filepath expected"

-- | Prints the version of @LayeredHaskell@.
version :: IO ()
version = do
    putStrLn $ "LayeredHaskell version " ++ showVersion LH.version