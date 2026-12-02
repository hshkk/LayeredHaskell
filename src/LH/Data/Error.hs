{- |
Module      : LH.Data.Error
Description : A generic interface for errors emitted by Layered Haskell.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides an interface for errors emitted by Layered Haskell,
and provides a few formatting helpers to aid in the construction of error messages.
-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Data.Error (
    -- * Errors
    LHsError (..), reportError,
    -- ** Reporting multiple errors
    LHsMaxError (..),
    -- ** Error codes
    ErrorCode, LHsHasErrorCode (..), errorCode,
    -- ** Formatting
    Label, 
    PossibleFix, possibleFix,
    Reason, reason,
    -- ** Underlining
    underline, underlines,
    -- ** Helper functions for spans
    -- | The following functions are intended to be used alongside 'underline' and 'underlines'.
    spanFrom, truncateSpan
    ) where

import Data.Text      (Text)

import Errata
import Errata.Styles

import qualified Data.Text      as Text
import qualified Data.Text.IO   as Text (putStrLn)
import qualified Data.Text.Lazy as LazyText

import LH.Data.SrcLoc (LHsPos (..), LHsSpan (..))
import LH.Text.Pretty ((<+>))

-------------------------------------------------------------------------------
-- Errors

-- | A type representing an error is obligated to implement two functions: 'renderError' and 'buildError'.
-- 
--   'renderError' displays an error as 'Text', whereas 'buildError' constructs the error message itself.
--   Note that 'renderError' has a default definition that will be sufficient in the vast majority of cases.
class LHsError a where
    -- | Renders an error as a message referencing the source text.
    renderError :: FilePath  -- ^ The filepath of the source text. 
                -> Text      -- ^ The source text itself.
                -> a         -- ^ An error.
                -> Text      -- ^ The resulting message.
    renderError file src err = 
        LazyText.toStrict (prettyErrors src [buildError file err])
    -- | Builds the message corresponding to an error.
    buildError  :: FilePath  -- ^ The filepath of the source text. 
                -> a         -- ^ An error.
                -> Errata    -- ^ A pretty-printable representation of the error.
                             --   This is where the error message itself should be written,
                             --   in addition to places in the source that it may need to point to.

-- | Prints an error to the terminal using 'renderError'.
reportError :: LHsError a
            => FilePath  -- ^ The filepath of the source text. 
            -> Text      -- ^ The source text itself.
            -> a         -- ^ An error.
            -> IO ()
reportError file src err = Text.putStrLn (renderError file src err)

-- | Multiple simultaneous errors are all printed.
-- 
--   'renderError' prints the errors separately, while 'buildError' merges them all into one.
instance LHsError a => LHsError [a] where
    renderError file src errs = 
        LazyText.toStrict (prettyErrors src (map (buildError file) errs))
    buildError file errs = 
        Errata 
            (Just (Text.intercalate "\n" [header | err <- built, Just header <- [errataHeader err]]))
            (concatMap errataBlocks built) 
            Nothing
      where built = map (buildError file) errs

-------------------------------------------------------------------------------
-- Errors up to a maximum

-- | A type for representing a number of errors simultaneously, but only up to a maximum.
newtype LHsMaxError a = LHsMaxError (Int, [a])

-- | Multiple simultaneous errors /up to a maximum/ are printed, 
--   then elided with the message @"...and @\(m-n\)@ more errors"@ 
--   if the number of errors \(m\) exceeds the maximum \(n\).
-- 
--   'renderError' prints the errors separately, while 'buildError' merges them all into one.
instance LHsError a => LHsError (LHsMaxError a) where
    renderError file src (LHsMaxError (n, errs)) =
        let m = length errs in
        renderError file src (take n errs) <> if m > n then andNMoreErrors (m - n) else ""
    buildError file (LHsMaxError (n, errs)) =
        let m = length errs in
        (buildError file (take n errs)) 
            { errataBody = 
                if m > n then Just $ andNMoreErrors (m - n) else Nothing 
            }

-- | Produces the message @"...and @\(n\)@ more errors"@.
andNMoreErrors :: Int -> Text
andNMoreErrors n = "\n...and" <+> Text.pack (show n) <+> "more" <+> errorPluralization n
    where
        errorPluralization :: Int -> Text
        errorPluralization 1 = "error"
        errorPluralization _ = "errors"

-------------------------------------------------------------------------------
-- Error codes

-- | An error code.
type ErrorCode = Text

-- | A type that can be displayed as an error code.
class LHsHasErrorCode a where
    -- | Creates an error code for an error.
    errorCodeWith   :: a -> ErrorCode

-- | Formats an error code with a prefix.
errorCode :: Text -- ^ A prefix, typically one or two characters.
          -> Text -- ^ A uniquely assigned error code, typically two integers.
          -> ErrorCode
errorCode pfx code = "\ESC[1;31m[" <> pfx <> code <> "]\ESC[0m"

-------------------------------------------------------------------------------
-- Formatting

-- | A label; the text associated with a 'Errata.Types.Pointer'.
type Label = Text

-- | A possible fix.
type PossibleFix = Text

-- | A reason.
type Reason = Text

-- | Formats a possible fix.
possibleFix :: Text -> PossibleFix
possibleFix s = "\ESC[34mpossible fix: " <> s <> "\ESC[0m"

-- | Formats a reason for an error.
reason :: Text -> PossibleFix
reason s = "reason: " <> s

-------------------------------------------------------------------------------
-- Underlining

-- | Underlines a __single-line__ span alongside a label.
underline :: FilePath    -- ^ The filepath of the source text.
          -> LHsSpan     -- ^ The source span to underline.
          -> Label       -- ^ A label.
          -> Block
underline file (LHsSpan (LHsPos l c) (LHsPos _ c')) label =
    blockSimple 
        fancyRedStyle 
        fancyRedPointer 
        file 
        Nothing
        (l, c, c', Just label) 
        Nothing

-- | Underlines a __single-line__ span alongside a label and a previous place in the source.
underlines :: FilePath               -- ^ The filepath of the source text.
           -> LHsSpan                -- ^ The primary source span to underline.
           -> Label                  -- ^ A label for the primary source span.
           -> Maybe (LHsSpan, Label) -- ^ A previous place in the source with a label.
           -> Block
underlines file main mainLabel Nothing = underline file main mainLabel
underlines file main mainLabel (Just (prev, prevLabel)) =
    blockConnected
        fancyRedStyle
        fancyRedPointer
        file
        Nothing
        (toPointer prev prevLabel)
        (toPointer main mainLabel)
        Nothing
    where
        toPointer (LHsSpan (LHsPos l c) (LHsPos _ c')) label = (l, c, c', Just label)

-------------------------------------------------------------------------------
-- Helper functions for spans in error messages

-- | Constructs a span of a given length starting at a given position.
spanFrom :: LHsPos    -- ^ The starting position of the span.
         -> Int       -- ^ The length of the span.
         -> LHsSpan
spanFrom pos len = LHsSpan pos (pos { posCol = posCol pos + len })

-- | Truncates a multi-line span, transforming it into a single-line span.
--   The source text is required to identify where the first line of the span ends.
truncateSpan :: LHsSpan 
             -> Text            -- ^ The source text itself.
             -> (LHsSpan, Bool) -- ^ The truncated span alongside a Boolean indicating whether the input was changed.
truncateSpan sp@(LHsSpan s@(LHsPos l c) (LHsPos l' _)) src
    | l == l'   = (sp, False)
    | otherwise = (LHsSpan s (LHsPos l c'), True)
    where
        c' = case drop (l - 1) (Text.lines src) of
            (x:_) -> max c (Text.length x + 1)
            []    -> c