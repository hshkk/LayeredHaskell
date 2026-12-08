{- |
Module      : LH.Feature.Pretty
Description : A pretty-printer for F.
Copyright   : (c) Hangil Kim, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
                  Kairon Johnson, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a pretty-printer for F.
-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Feature.Pretty (
    -- * Pretty-printing
    pprDecl,
    pprExpr,
    pprBin,
    pprPat,
    pprType
    ) where

-------------------------------------------------------------------------------
-- Pretty-printers

-- | Pretty-prints a declaration.
pprDecl :: LHsDecl -> Text
pprDecl (LHsEqn x ps e) =
    hsep $ pprId x : map (pprPatPrec 11 . un) (toList ps) ++ ["=", pprExpr (un e)]

-- | Pretty-prints an expression with a precedence y and a Boolean t.
--   y is the lowest operator precedence allowed without parentheses.
--   t = True if there is more text on the same line that a lambda, if, let, or case would otherwise extend across.
pprExprPrec :: Int -> Bool -> LHsExpr -> Text
pprExprPrec y t (LHsLam ps e) =
    pprOpen y t $
        "\\" <> hsep (map (pprPatPrec 11 . un) (toList ps)) <+> "->" <+> pprExpr (un e)
pprExprPrec _ _ (LHsPre op)   = "(" <> pprBin (un op) <> ")"

-- | Pretty-prints a binary operator.
pprBin :: LHsBin -> Text
pprBin LHsFunApp  = "$"
pprBin LHsFunComp = "."

-- | Pretty-prints a pattern with a precedence y.
--   y = 11 when we're pretty-printing a constructor argument, 
--   y = 6 when we're to the left of a cons pattern,
--   y = 5 when we're to the right of a cons pattern,
--   and y = 0 otherwise.
pprPatPrec :: Int -> LHsPat -> Text
pprPatPrec _ (LHsPVar x) = pprId x
pprPatPrec _ LHsPWild    = "_"

-- | Pretty-prints a type with a precedence y.
--   y = 2 when we're pretty-printing a type constructor argument,
--   y = 1 when we're to the left of '->',
--   and y = 0 otherwise.
pprTypePrec :: Int -> LHsType -> Text
pprTypePrec y (LHsTyFn t1 t2)  =
    paren (y > 0) (pprTypePrec 1 (un t1) <+> "->" <+> pprType (un t2))