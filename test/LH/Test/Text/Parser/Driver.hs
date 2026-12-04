-------------------------------------------------------------------------------
-- This module serves as the driver for Layered Haskell's parser tests.
-- An abstract syntax tree is printed out by this program, 
-- which is then checked against an expected output.
module Main (main) where

import System.Environment (getArgs)
import System.Exit        (die)

import qualified Data.Text.IO as Text (readFile)

import LH.Control.Partial   (Partial (..), triage)
import LH.Data.Error        (reportError)
import LH.Feature.Parser    (parseProgram)
import LH.Text.Parser.Error (laterError)

import qualified LH.Feature.Upp.Parser as Upp (parseProgram)

-- | Takes a single filepath, parses it, and prints out the AST.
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