{-# LANGUAGE OverloadedStrings #-}
module Main where

import Data.Maybe         (isJust)
import Data.Version       (showVersion)
import System.Environment (getArgs)
import System.Exit        (die)

import qualified Data.Sequence as Seq
import qualified Data.Text.IO as Text

import LH.Data.Error        (renderError)
import LH.Data.SrcLoc       (LHsSpan(LHsSpan))
import LH.Feature.Parser    (parseProgram)
import LH.Text.Parser.Error (LHsTextError(ParseError, LayerError), layerReason)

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
                Left err -> do
                    let renderErrors errs = Text.putStrLn (renderError file src errs) >> die ""
                        lyrErr uppAst = let (label, fix) = layerReason err uppAst in LayerError err label fix
                        -- We'll only emit the layer error if the one erroneous token is sufficient to identify the issue.
                        -- If not, we will default to a normal syntax error. This is because since Upp errored,
                        -- we don't have an AST to search (hence Seq.empty), so we want to ensure we have something meaningful here.
                        suff = isJust (fst (layerReason err Seq.empty))
                    case Upp.parseProgram src of
                        Right uppAst -> renderErrors [lyrErr uppAst]
                        Left  uppErr -> renderErrors $ case laterError err uppErr of
                            -- Upp rejects the same token (or fails in some other way), so the program is invalid in every layer.
                            Nothing -> [err]
                            Just later
                                -- Upp got past the token the lower layer rejected, so that token must correspond to a disabled feature.
                                -- But since Upp errored as well, there must be a syntax error later in the file. In this case,
                                -- we'll emit the layer error first, since it's the first error that appeared.
                                | suff      -> [lyrErr Seq.empty]
                                | otherwise -> [err, later]
                Right ast -> print ast
        _ -> die "1 filepath expected"

-- | The uppermost parser's error, if it lies after the lower layer's error.
--   Upp got past the token the lower layer rejected, so this error is later in the file and is invalid in every layer.
--   Only its location and token are kept, since the expected tokens might come from layers above the student's.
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