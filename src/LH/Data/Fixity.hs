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
A /fixity/ is a pair of an operator's associativity and numeric precedence.
-}
module LH.Data.Fixity (
    -- * Operator associativities
    Assoc (..), 
    -- * Operator fixities
    Fixity (..)
    ) where

-- | The associativity of an operator.
data Assoc = AssocLeft | AssocRight | AssocNone
    deriving (Eq, Show, Read)

-- | The fixity of an operator, which is represented as a pair of its associativity and numeric precedence.
--   By and large, the fixity of an operator in Layered Haskell matches its exact fixity in Haskell.
data Fixity = Fixity { assoc :: Assoc, prec :: Int }
    deriving (Eq, Show, Read)