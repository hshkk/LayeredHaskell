{-# LANGUAGE OverloadedStrings #-}
module Main where

import Data.Version       (showVersion)
import System.Environment (getArgs)
import System.Exit        (die)

import qualified Data.Text.IO as Text

import LH.Data.Error        (renderError)
import LH.Feature.Parser    (parseProgram)
import LH.Text.Parser.Error (LHsTextError(LayerError), layerReason)

import qualified LH.Feature.Upp.Parser as Upp (parseProgram)

import qualified Paths_LayeredHaskell  as LH  (version)

-- | Currently takes a single filepath, parses it, and prints out the AST.
main :: IO ()
main = do
    files <- getArgs
    case files of
        [file] -> do
            src <- Text.readFile file
            case parseProgram src of
                Left err ->
                    case Upp.parseProgram src of
                        -- If the uppermost parser fails, then display just that error.
                        Left _ -> do
                            Text.putStrLn (renderError file src err)
                            die "" 
                        -- If the uppermost parser succeeds, then display a layer error.
                        Right uppAst -> do
                            let (label, fix) = layerReason err uppAst
                            Text.putStrLn (renderError file src (LayerError err label fix))
                            die ""
                Right ast -> print ast
        _ -> die "1 filepath expected"

-- | Prints the version of @LayeredHaskell@.
version :: IO ()
version = do
    putStrLn $ "LayeredHaskell version " ++ showVersion LH.version