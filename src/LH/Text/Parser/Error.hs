{- |
Module      : LH.Text.Parser.Error
Description : Lexical and syntax errors.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a representation of lexical and syntax errors, including those that are layer-specific.
-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Text.Parser.Error (
    -- * Errors
    LHsTextError (..)
    ) where

import Data.Char  (isAscii)
import Data.Text  (Text)

import Errata

import qualified Data.Text as Text

import LH.Data.Error
import LH.Data.SrcLoc 
    (LHsPos (..), LHsSpan (..))
import LH.Text.Pretty
    ((<+>), quotes)
import LH.Text.Token  
    (LHsToken (..), pprToken, isVirtual, isKeyword, isOperator)

-------------------------------------------------------------------------------
-- Text-related errors

-- | A text-related error emitted by the lexer or parser.
data LHsTextError
    = LexicalError    !LHsPos !Text         -- ^ A lexical error emitted by Alex.
    | UnclosedComment !LHsPos               -- ^ An unclosed multi-line comment error emitted by Alex.
    | ParseError      !LHsSpan !LHsToken !(Maybe (LHsSpan, Text))
        -- ^ A parse error emitted by Happy. 
        --
        --   The first argument indicates where an unexpected token starts and ends in the source.
        --   The (optional) third argument is a previous place in the source alongside a label.
    | LayerError      LHsTextError
        -- ^ A parse error emitted /outside/ of Happy.
        --
        --   'LayerError's are emitted if a program is rejected by a generated parser but accepted by the uppermost parser.
        --   Since the Happy parsers only emit 'ParseError's, 'ParseError's are converted to 'LayerError's when only the uppermost parser succeeds.
        --   __Therefore, the argument to 'LayerError' will always be a 'ParseError'.__
    deriving (Eq, Show)

-- | The error code prefix for text-related errors.
errorCodePrefix :: Text
errorCodePrefix = "T"

-- | Creates an error code for text-related errors.
--
--   Lexical errors (00-09)
--       00: Generic lexical error
--       01: Unclosed comment
--   Parse errors   (10-19)
--       10: Generic syntax error
--       11: Syntax error at a virtual token
--   Layer errors    (90-99)
--       90: Generic layer error
--       91: Unavailable keyword
--       92: Unavailable binary operator
errorCodeWith :: LHsTextError -> Text
errorCodeWith (LexicalError _ _)  = errorCode errorCodePrefix "00"
errorCodeWith (UnclosedComment _) = errorCode errorCodePrefix "01"
errorCodeWith (ParseError _ bad _)
    | isVirtual  bad = errorCode errorCodePrefix "11"
    | otherwise      = errorCode errorCodePrefix "10"
errorCodeWith (LayerError (ParseError _ bad _))
    | isKeyword  bad = errorCode errorCodePrefix "91"
    | isOperator bad = errorCode errorCodePrefix "92"
errorCodeWith (LayerError _) = errorCode errorCodePrefix "90"

instance LHsError LHsTextError where
    buildError file err@(LexicalError pos bad) =
        errataSimple
            (Just $ errorCodeWith err <+> "Unexpected" <+> quotes bad)
            (underline file (pos +> Text.length bad) "not sure how to interpret this symbol")
            unicodeHint
            where
                unicodeHint
                    | Text.any (not . isAscii) bad =
                        Just $ possibleFix $ 
                            "use only ASCII characters in program text\n"
                            <> reason "outside of comments, Layered Haskell does not support Unicode symbols"
                    | otherwise = Nothing
    buildError file err@(UnclosedComment pos) =
        errataSimple
            (Just $ errorCodeWith err <+> "Unclosed comment")
            (underline file (pos +> 2) "this comment is never closed")
            commentHint
        where
            commentHint = Just $ possibleFix $
                "add" <+> quotes "-}" <+> "somewhere after" <+> quotes "{-" <+> "to close the comment"
    buildError file err@(ParseError (LHsSpan start end) bad prev) =
        errataSimple
            (Just $ errorCodeWith err <+> "Syntax error")
            (underlines file main (parseErrorLabel bad) prev)
            Nothing
        where
            -- Virtual tokens have an empty span, so we underline at least one character.
            main = LHsSpan start (end { posCol = max (posCol end) (posCol start + 1) })
    buildError file err@(LayerError (ParseError sp bad _)) =
        errataSimple
            (Just $ errorCodeWith err <+> "Layer-specific syntax error")
            (underline file sp (layerErrorLabel bad))
            (layerErrorBody bad)
    -- Note that the error code displayed here will be the error code of `err', not a LayerError code.
    -- This is acceptable, since LayerError will in fact only ever hold a ParseError.
    -- TODO: It might even be prudent to throw an error here, 
    --       but it may be more advantageous to rethink the encoding of LayerError instead.
    buildError file (LayerError err) = buildError file err

-- | Labels for unexpected tokens in 'ParseError's.
parseErrorLabel :: LHsToken -> Text
parseErrorLabel LHsTkVSemi  = "a new definition starts here, but the previous one is incomplete"
parseErrorLabel LHsTkVClose = "something above this is incomplete"
parseErrorLabel _           = "this was not expected here"

-- | Labels for unexpected tokens in 'LayerError's.
layerErrorLabel :: LHsToken -> Text
layerErrorLabel bad
    | isKeyword  bad = "keyword" <+> quotes (pprToken bad) <+> "is not enabled"
    | isOperator bad = "operator" <+> quotes (pprToken bad) <+> "is not enabled"
    | otherwise      = "this was not expected here"

-- | Possible fixes for 'LayerError's.
layerErrorBody :: LHsToken -> Maybe Text
layerErrorBody bad
    | isKeyword  bad = Just $ possibleFix $ 
        "remove all instances of" <+> quotes (pprToken bad) <+> "or switch to a layer enabling it"
    | isOperator bad = Just $ possibleFix $ 
        "remove all instances of" <+> quotes (pprToken bad) <+> "or switch to a layer enabling it"
    | otherwise      = Nothing