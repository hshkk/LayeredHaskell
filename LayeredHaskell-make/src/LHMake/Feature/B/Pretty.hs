{- |
Module      : LH.Feature.Pretty
Description : A pretty-printer for B.
Copyright   : (c) Hangil Kim, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
                  Kairon Johnson, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a pretty-printer for B.
-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Feature.Pretty (
    -- * Pretty-printing
    pprExpr, pprVal,
    pprBin,
    pprType
    ) where

-------------------------------------------------------------------------------
-- Pretty-printers

-- | Pretty-prints an expression with a precedence y and a Boolean t.
--   y is the lowest operator precedence allowed without parentheses.
--   t = True if there is more text on the same line that a lambda, if, let, or case would otherwise extend across.
pprExprPrec :: Int -> Bool -> LHsExpr -> Text
pprExprPrec y _ (LHsInt n) = paren (n < 0 && y > 6) (Text.pack (show n))
pprExprPrec y t (LHsIf e1 e2 e3) =
    pprOpen y t $ hsep ["if", pprExpr (un e1), "then", pprExpr (un e2), "else", pprExpr (un e3)]
pprExprPrec y t (LHsNeg e) =
    paren (y > 6) ("-" <> pprExprPrec 7 (t && y <= 6) (un e))

-- | Pretty-prints a binary operator.
pprBin :: LHsBin -> Text
pprBin LHsAdd = "+"
pprBin LHsSub = "-"
pprBin LHsMul = "*"
pprBin LHsOr  = "||"
pprBin LHsAnd = "&&"
pprBin LHsLt  = "<"
pprBin LHsGt  = ">"
pprBin LHsLte = "<="
pprBin LHsGte = ">="
pprBin LHsEq  = "=="
pprBin LHsNeq = "/="

-- | Pretty-prints a value with a precedence y.
--   y = 11 when we're pretty-printing a constructor argument, otherwise y = 0.
--
--   Closures are pretty-printed as "<function>".
pprValPrec :: Int -> LHsVal -> Text
pprValPrec y (LHsVInt n) = paren (n < 0 && y > 10) (Text.pack (show n))

-- | Pretty-prints a pattern with a precedence y.
--   y = 11 when we're pretty-printing a constructor argument, 
--   y = 6 when we're to the left of a cons pattern,
--   y = 5 when we're to the right of a cons pattern,
--   and y = 0 otherwise.
pprPatPrec :: Int -> LHsPat -> Text
pprPatPrec y (LHsPInt n)    = paren (n < 0 && y > 10) (Text.pack (show n))
pprPatPrec y (LHsPCon c ps) =
    pprApp (y > 10) (pprId c) (map (pprPatPrec 11 . un) (toList ps))

-- | Pretty-prints a type with a precedence y.
--   y = 2 when we're pretty-printing a type constructor argument,
--   y = 1 when we're to the left of '->',
--   and y = 0 otherwise.
pprTypePrec :: Int -> LHsType -> Text
pprTypePrec y (LHsTyCon c ts)  =
    pprApp (y > 1) (pprId c) (map (pprTypePrec 2 . un) (toList ts))