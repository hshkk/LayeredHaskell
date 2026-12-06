-------------------------------------------------------------------------------
-- This module serves as the driver for Layered Haskell's parser tests.
-- It uses existing Show instances to print abstract syntax trees or errors as is.
-- In the tests themselves, existing Read instances are used to parse and validate the output.
module Main (main) where

import System.Environment (getArgs)
import System.Exit        (die)

import qualified Data.Text.IO as Text (readFile)

import LH.Control.Partial   (Partial (..), triage)
import LH.Feature.Parser    (parseProgram)
import LH.Text.Parser.Error (laterError)

import qualified LH.Feature.Upp.Parser as Upp (parseProgram)

-- | Takes a single filepath, parses it, and prints the AST/error.
main :: IO ()
main = do
    files <- getArgs
    case files of
        [file] -> do
            src <- Text.readFile file
            case triage laterError (parseProgram src) (Upp.parseProgram src) of
                Okay ast   -> print ast
                Fail _ err -> print err
        _ -> die "1 filepath expected"