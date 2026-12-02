{-# LANGUAGE OverloadedStrings #-}
module Main where

import Data.Maybe         (isJust)
import Data.Version       (showVersion)
import System.Environment (getArgs)
import System.Exit        (die)

import qualified Data.Sequence as Seq
import qualified Data.Text.IO  as Text (readFile)

import LH.Data.Error        (reportError)
import LH.Data.SrcLoc       (LHsSpan(LHsSpan))
import LH.Feature.Parser    (parseProgram)
import LH.Text.Parser.Error (LHsTextError(ParseError, LayerError), layerReason)

import qualified LH.Feature.Upp.Parser as Upp (parseProgram, parsePartialProgram)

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
                        -- We'll only emit the layer error if the one erroneous token is sufficient to identify the issue.
                        -- Since Upp errored, we don't have an AST to search (hence Seq.empty), 
                        -- so we want to ensure we have something meaningful here.
                        suff = isJust (fst (layerReason err Seq.empty))
                    case Upp.parseProgram src of
                        Right uppAst -> (reportError file src $ lyrErr uppAst) >> die ""
                        Left  uppErr -> (reportError file src $ case laterError err uppErr of
                            -- Upp rejects the same token (or fails some other way), so the program is invalid in every layer.
                            Nothing    -> err
                            -- Upp got past the token the lower layer rejected, 
                            -- so that token must correspond to a disabled feature.
                            -- But since Upp errored as well, there must be a syntax error later in the file.
                            -- The layer error will be emitted only if the token is sufficient to identify the error source. 
                            -- Otherwise, the later error is emitted.
                            Just later -> 
                                let uppPartialAst = Upp.parsePartialProgram src in
                                -- If even the partial parser fails to produce a result for the first declaration
                                -- and the erroneous token is not sufficient to identify a layer error, we default
                                -- to the later generic, but nevertheless unambiguous syntax error.
                                if Seq.null uppPartialAst && not suff then later else lyrErr uppPartialAst) >> die ""
                Right ast -> print ast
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