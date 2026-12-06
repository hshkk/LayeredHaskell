{- |
Module      : LH.Text.Pretty
Description : Formatting 'Data.Text' values.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a set of convenient definitions for formatting 'Data.Text' values.
-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Text.Pretty (
    -- * Formatting
    (<+>), (<&>), quotes
    ) where

import Data.Text (Text)

-- | Adds quotes around a 'Text' value.
quotes :: Text -> Text
quotes s = "'" <> s <> "'"

infixr 6 <+>

-- | Concatenates two 'Text' values together with a space in between.
(<+>) :: Text -> Text -> Text
a <+> b = a <> " " <> b

infixr 5 <&>

-- | Separates two 'Text' values with a newline.
(<&>) :: Text -> Text -> Text
a <&> b = a <> "\n" <> b