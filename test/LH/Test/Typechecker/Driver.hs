-------------------------------------------------------------------------------
-- This module serves as the driver for Layered Haskell's typechecker tests.
-- 
-- TODO: This is a placeholder.
module Main (main) where

import System.Environment (getArgs)
import System.Exit        (die)

import qualified Data.Text.IO as Text (readFile)

import LH.Control.Partial   (Partial (..), triage)
import LH.Feature.Parser    (parseProgram)
import LH.Text.Parser.Error (laterError)

import qualified LH.Feature.Upp.Parser as Upp (parseProgram)

-- | Takes a number of filepaths, parses the contents, and prints the ASTs/errors each on their own line.
main :: IO ()
main = do
    files <- getArgs
    case files of
        [] -> die "at least 1 filepath expected"
        _  -> mapM_ parseFile files

parseFile :: FilePath -> IO ()
parseFile file = do
    src <- Text.readFile file
    print (triage laterError (parseProgram src) (Upp.parseProgram src))