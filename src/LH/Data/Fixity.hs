{- |
Module      : LH.Data.Fixity
Description : Operator fixities.
Copyright   : (c) Hangil Kim, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
                  Kairon Johnson, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a datatype representation of operator fixities.
-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Data.Fixity (
    -- * Operator fixities
    LHsFixity (..), 
    -- ** Associativities
    LHsAssoc (..), pprAssoc
    ) where

import Data.Text (Text)

-- | The /fixity/ of an operator, which is represented as a pair of its associativity and numeric precedence.
--   By and large, the fixity of an operator in Layered Haskell matches its exact fixity in Haskell.
--
--   The module @LH.Feature.AbsSyn@ defines, for features with infix operators, a map @fixityOf :: LHsBin -> LHsFixity@
--   mapping binary operators to their fixities.
data LHsFixity = LHsFixity { assoc :: LHsAssoc, prec :: Int }
    deriving (Eq, Show, Read)

-- | The associativity of an operator.
data LHsAssoc 
    = AssocLeft
    | AssocRight
    | AssocNone
    deriving (Eq, Show, Read)

-- | Pretty-prints an operator associativity.
pprAssoc :: LHsAssoc -> Text
pprAssoc AssocLeft  = "left-associative"
pprAssoc AssocRight = "right-associative"
pprAssoc AssocNone  = "non-associative"