{- |
Module      : LH.Feature.AbsSyn
Description : The abstract syntax for F.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides abstract syntax definitions for F.
-}
module LH.Feature.AbsSyn (
    -- * Expressions
    LHsExpr (..),
    -- ** Binary operators
    LHsBin (..),
    -- ** Patterns
    LHsPat (..),
    -- * Types
    LHsType (..),
    -- * Operator fixities
    fixityOf
    ) where

import Data.Sequence  (Seq)

import LH.Data.SrcLoc (L)

-- | An expression.
data LHsExpr
    = LHsLam (Seq (L LHsPat)) (L LHsExpr)     -- ^ A lambda abstraction.
    | LHsPre (L LHsBin)                       -- ^ A binary operator written in prefix notation.

-- | A binary operator.
data LHsBin
    = LHsFunApp                               -- ^ Function application.
    | LHsFunComp                              -- ^ Function composition.
    deriving (Eq, Show, Read)

-- | A pattern.
data LHsPat
    = LHsPVar Id                              -- ^ A pattern variable.
    | LHsPWild                                -- ^ The wildcard pattern.

-- | A type.
data LHsType
    = LHsTyFn (L LHsType) (L LHsType)         -- ^ A function type.

-- | Maps operators to their fixities.
fixityOf :: LHsBin -> LHsFixity
fixityOf LHsFunComp = LHsFixity AssocRight 9
fixityOf LHsFunApp  = LHsFixity AssocRight 0
