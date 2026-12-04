{-# LANGUAGE OverloadedStrings #-}
module Main where

import Data.Version       (showVersion)
import System.Environment (getArgs)
import System.Exit        (die)

import qualified Data.Text.IO  as Text (readFile)

import LH.Control.Partial   (Partial (..), triage)
import LH.Data.Error        (reportError)
import LH.Data.SrcLoc       (LHsSpan (LHsSpan))
import LH.Feature.Parser    (parseProgram)
import LH.Text.Parser.Error (LHsTextError (ParseError))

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

-- | Produces the uppermost parser's error if it occurs /after/ the enabled layer's error.
--   This is called when the uppermost parser got past the token the enabled layer rejected,
--   but it errored for some different reason at a later point.
laterError :: LHsTextError -- ^ The lower layer's error.
           -> LHsTextError -- ^ The uppermost layer's error.
           -> Maybe LHsTextError
laterError (ParseError (LHsSpan s _) _ _ _) (ParseError usp@(LHsSpan u _) tok prev _)
    | u > s = Just (ParseError usp tok prev [])
laterError _ _ = Nothing

-- | Prints the version of @LayeredHaskell@.
version :: IO ()
version = do
    putStrLn $ "LayeredHaskell version " ++ showVersion LH.version