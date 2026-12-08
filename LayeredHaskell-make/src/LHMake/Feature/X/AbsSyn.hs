{- |
Module      : LH.Feature.AbsSyn
Description : The abstract syntax for X.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides abstract syntax definitions for X.
-}
module LH.Feature.AbsSyn (
    -- * Expressions
    LHsExpr (..),
    -- ** Binary operators
    LHsBin (..),
    -- ** Patterns
    LHsPat (..),
    -- * Types
    LHsType (..)
    ) where

import Data.Sequence  (Seq)

import LH.Data.Fixity (LHsFixity (..), LHsAssoc (..))
import LH.Data.SrcLoc (L)

data LHsExpr
    = LHsBin (L LHsBin) (L LHsExpr) (L LHsExpr)    -- ^ A binary operation.

{-# WARNING LHsBin "X has no binary operators. It must be accompanied by B or F." #-}
-- | A binary operator. 
--
--   Note that binary operations in LHsExpr are provided by F, which L depends on.
data LHsBin
