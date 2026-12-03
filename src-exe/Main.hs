{-# LANGUAGE OverloadedStrings #-}
module Main where

import Data.Maybe         (isJust)
import Data.Version       (showVersion)
import System.Environment (getArgs)
import System.Exit        (die)

import qualified Data.Sequence as Seq
import qualified Data.Text.IO  as Text (readFile)

import LH.Data.Error        (reportError)
import LH.Feature.Parser    (parseProgram)
import LH.Text.Parser.Error (LHsTextError(LayerError), layerReason)

import qualified LH.Feature.Upp.Parser as Upp (parsePartialProgram)

import qualified Paths_LayeredHaskell  as LH  (version)

-- | Currently takes a single filepath, parses it, and prints out the AST.
main :: IO ()
main = do
    files <- getArgs
    case files of
        [file] -> do
            src <- Text.readFile file
            case parseProgram src of
                Left err -> do
                    let lyrErr uppAst = let (label, fix) = layerReason err uppAst in LayerError err label fix
                    let uppPartialAst = Upp.parsePartialProgram src
                    reportError file src (lyrErr uppPartialAst) >> die ""
                Right ast -> print ast
        _ -> die "1 filepath expected"

-- | Prints the version of @LayeredHaskell@.
version :: IO ()
version = do
    putStrLn $ "LayeredHaskell version " ++ showVersion LH.version