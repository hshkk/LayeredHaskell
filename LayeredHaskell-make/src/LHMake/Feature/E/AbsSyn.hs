{- |
Module      : LH.Feature.AbsSyn
Description : The abstract syntax for E.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides abstract syntax definitions for E.
-}
{-# OPTIONS_HADDOCK hide #-}
module LH.Feature.AbsSyn (
    -- * Identifiers
    Id, 
    -- * Programs
    LHsProg,
    -- * Declarations
    LHsDecl (..),
    -- ** Expressions and values
    LHsExpr (..), LHsVal (..),
    -- ** Patterns
    LHsPat (..),
    -- ** Types
    LHsType,
    -- * Environments
    LHsEnv, LHsTEnv
    ) where

import Data.Map       (Map)
import Data.Sequence  (Seq)
import Data.Text      (Text)

import LH.Data.SrcLoc (L)

-- | An identifier.
type Id = L Text

-- | A program.
type LHsProg = Seq (L LHsDecl)

-- | A declaration.
data LHsDecl
    = LHsEqn  Id (Seq (L LHsPat)) (L LHsExpr) -- ^ An equation.
    | LHsSig  Id (L LHsType)                  -- ^ A type signature.
    deriving (Eq, Show, Read)

-- | An expression.
data LHsExpr
    = LHsVar Id                               -- ^ A variable.
    | LHsCon Id                               -- ^ A constructor.
    | LHsApp (L LHsExpr) (L LHsExpr)          -- ^ An application.
    | LHsLet (Seq (L LHsDecl)) (L LHsExpr)    -- ^ A @let@ expression.
    deriving (Eq, Show, Read)

-- | A value.
data LHsVal
    = LHsVCon Id (Seq LHsVal)                 -- ^ A constructor.
    | LHsClos LHsEnv (L LHsExpr)              -- ^ A closure (a pair of an environment and an expression), implementing lexical scoping.
    deriving (Eq, Show, Read)

{-# WARNING LHsType "E has no accessible patterns. The following is only used when F is enabled." #-}
-- | A pattern.
data LHsPat
    = LHsPVar Id                              -- ^ A pattern variable.
                                              --   The parser for E explicitly does not parse this,
                                              --   but it must be included since B and D need not be enabled alongside F,
                                              --   which does provide patterns in equations.
    deriving (Eq, Show, Read)

-- {-# WARNING LHsType "E has no types. It must be accompanied by B or D." #-}
-- -- | A type.
-- data LHsType

-- | Environments map variables to values.
type LHsEnv = Map Id LHsVal

-- | Type environments map variables to types.
type LHsTEnv = Map Id LHsType