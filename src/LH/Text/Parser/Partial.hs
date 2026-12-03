{- |
Module      : LH.Text.Parser.Partial
Description : Partial parsing.
Copyright   : (c) Hangil Kim, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
                  Kairon Johnson, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides facilities for parsing a maximal prefix of the input, à la Happy's @%partial@ directive.
-}
module LH.Text.Parser.Partial (
    lexer, parsePartial, failOrStop
    ) where

import Control.Monad (unless)
import Control.Monad.Except (catchError, throwError)
import Control.Monad.State.Strict (gets, get, put)
import Data.Text (Text)

import qualified Data.Text as Text

import LH.Control.Partial
import LH.Data.SrcLoc
import LH.Text.Lexer (scanToken)
import LH.Text.Parser.Error
import LH.Text.Parser.Monad

lexer :: (LHsLexeme -> LHsParser a) -> LHsParser a
lexer cont = do
    mode <- gets stMode
    case mode of
        Strict  -> scanToken >>= cont
        Lenient -> do
            testBoundary cont
            catchError scanToken failOrStop >>= cont

-- | Determines: "if the input ended right here, would the parser accept it?"
testBoundary :: (LHsLexeme -> LHsParser a) -> LHsParser ()
testBoundary k = do
    here <- get
    let sfx = aiText (stInput here)
    unless (Text.null sfx) $ do
        put here { stInput = (stInput here) { aiText = Text.empty, aiBytes = [] } }
        accepted <- catchError (True <$ (scanToken >>= k)) (const (return False))
        put here { stSuffix = if accepted then Just sfx else stSuffix here }

failOrStop :: LHsTextError -> LHsParser a
failOrStop err = do
    sfx <- gets stSuffix
    throwError (maybe err PartialStop sfx)

parsePartial :: LHsParser res -> Text -> Partial LHsTextError res
parsePartial p src =
    case runLHsParser p src of
        Right res -> Okay res
        Left  err -> Fail pfx err
    where
        pfx = case runLHsParserLenient p src of
            Left (PartialStop rest) ->
                either 
                    (const Nothing) 
                    Just
                    (runLHsParser p (Text.dropEnd (Text.length rest) src))
            _ -> Nothing
