{- |
Module      : LH.Feature.Pretty
Description : A pretty-printer for C.
Copyright   : (c) Hangil Kim, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
                  Kairon Johnson, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a pretty-printer for C.
-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Feature.Pretty (
    -- * Pretty-printing
    pprExpr
    ) where

-------------------------------------------------------------------------------
-- Pretty-printers

-- | Pretty-prints an expression with a precedence y and a Boolean t.
--   y is the lowest operator precedence allowed without parentheses.
--   t = True if there is more text on the same line that a lambda, if, let, or case would otherwise extend across.
pprExprPrec :: Int -> Bool -> LHsExpr -> Text
pprExprPrec y t (LHsCase e as) =
    pprOpen y t $ vsep $
        ("case" <+> pprExpr (un e) <+> "of") : map (indent 2 . pprAlt) (toList as)

-- | Pretty-prints a case alternative.
pprAlt :: LHsAlt -> Text
pprAlt (p, e) = pprPat (un p) <+> "->" <+> pprExpr (un e)
