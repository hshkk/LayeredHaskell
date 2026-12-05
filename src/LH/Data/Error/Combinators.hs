{- |
Module      : LH.Data.Error.Combinators
Description : Formatting error messages.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a number of type synonyms and helper functions to aid in the construction of error messages.
-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Data.Error.Combinators (
    -- * Error codes
    ErrorCode, LHsHasErrorCode (..), errorCode,
    -- * Labels
    Label,
    -- ** Possible fixes
    PossibleFix, possibleFix,
    -- ** Reasons
    Reason, reason,
    -- * Combinators
    unexpected, since,
    -- ** Indicating disabled features
    isNotEnabled, areNotEnabled, butNotAlwaysEnabled,
    -- ** Recommendations
    maybeYouMeant,
    usesForNot
    ) where

import Data.Text (Text)

import LH.Text.Pretty ((<+>), (<&>))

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

-- | Formats a possible fix.
possibleFix :: Text -> PossibleFix
possibleFix fix = "\ESC[34mpossible fix: " <> fix <> "\ESC[0m"

-- | A reason.
type Reason = Text

-- | Formats a reason for an error message.
reason :: Text -> Reason
reason rsn = "reason: " <> rsn

-------------------------------------------------------------------------------
-- Combinators

-- | > unexpected == "this was not expected here"
unexpected :: Label
unexpected = "this was not expected here"

-- | Indicates that a singular input is not enabled.
--
-- > isNotEnabled "this feature" == "this feature is not enabled"
isNotEnabled :: Text -> Text
isNotEnabled a = a <+> "is not enabled"

-- | Indicates that a plural input is not enabled.
--
-- > areNotEnabled "these features" == "these features are not enabled"
areNotEnabled :: Text -> Text
areNotEnabled a = a <+> "are not enabled"

-- | Indicates that an input is not always enabled.
--
-- > butNotAlwaysEnabled "this is fine" == "this is fine, but it isn't enabled in every layer"
butNotAlwaysEnabled :: Text -> Text
butNotAlwaysEnabled a = a <> ", but it isn't enabled in every layer"

-- | Recommends a replacement as a possible fix.
--
-- @
-- maybeYouMeant ('LH.Text.Pretty.quotes' "length") 
--     == "possible fix: maybe you meant \'length\'?"
-- @
maybeYouMeant :: Text -> PossibleFix
maybeYouMeant a = possibleFix $ "maybe you meant" <+> a <> "?"

-- | Indicates that a symbol may have been used erroneously, and recommends a replacement.
--
-- @
-- usesForNot ('LH.Text.Pretty.quotes' "==") "equality" ('LH.Text.Pretty.quotes' "=")
--     == "Layered Haskell uses \'==\' for equality, not \'=\'"
-- @
usesForNot :: Text -- ^ Layered Haskell uses ...
           -> Text -- ^ for ..., 
           -> Text -- ^ not ...
           -> Reason
usesForNot u f n = "Layered Haskell uses" <+> u <+> "for" <+> f <> ", not" <+> n

-- | Adds a 'reason' for an error message. 'since' is intended to be used in infix form.
--
-- > "this is bad!" `since` "it's not allowed"
-- >     == "this is bad!
-- >         reason: it's not allowed"
since :: Text    -- ^ An error message.
      -> Reason  -- ^ A reason.
      -> Text
since a rsn = a <&> reason rsn