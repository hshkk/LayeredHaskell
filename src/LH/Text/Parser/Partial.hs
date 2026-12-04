{- |
Module      : LH.Text.Parser.Partial
Description : Partial parsing.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a parsing and lexing function used internally by the parser(s) of Layered Haskell.
-}
module LH.Text.Parser.Partial (
    -- * Parsing
    parse, 
    -- * Lexing
    lexer
    ) where

import Control.Monad              (unless)
import Control.Monad.Except       (catchError)
import Control.Monad.State.Strict (get, gets, put)

import Data.Text (Text)
import qualified Data.Text as Text

import LH.Control.Partial   (Partial (..))
import LH.Data.SrcLoc       (LHsLexeme)
import LH.Text.Lexer        (scanToken)
import LH.Text.Parser.Error (LHsTextError)
import LH.Text.Parser.Monad

-- | Parses an input.
--
--   The strict parser (see 'LH.Text.Parser.Monad.Strict') will always run first. If it succeeds, we proceed with no issues.
--   Now if it fails, the lenient parser (see 'LH.Text.Parser.Monad.Lenient') is then used. 
--   'parse' will search for where the maximal acceptable prefix ends, and then the text before that point is strictly parsed.
parse :: LHsParser a -> Text -> Partial LHsTextError a
parse p src = case runLHsParser p src of
    Right res -> Okay res
    Left  err -> Fail pfx err
    where
        pfx = case snd (runLHsParserWith (Lenient Nothing) p src) of
            st | Lenient (Just sfx) <- stMode st ->
                either (const Nothing) Just (runLHsParser p (Text.dropEnd (Text.length sfx) src))
            _ -> Nothing

-- | Lexes a single token and continues. 'lexer' is passed into the @%lexer@ directive.
lexer :: (LHsLexeme -> LHsParser a) -> LHsParser a
lexer cont = do
    mode <- gets stMode
    case mode of
        Strict    -> scanToken >>= cont
        Lenient _ -> canStopAt cont >> scanToken >>= cont

-- | Determines whether the parser can stop at a certain point while also producing a valid ouptut.
canStopAt :: (LHsLexeme -> LHsParser a) -> LHsParser ()
canStopAt cont = do
    here <- get
    let sfx = aiText (stInput here)
    unless (Text.null sfx) $ do
        put here { stInput = (stInput here) { aiText = Text.empty, aiBytes = [] } }
        accepted <- catchError (True <$ (scanToken >>= cont)) (const (return False))
        put here { stMode = if accepted then Lenient (Just sfx) else stMode here }
