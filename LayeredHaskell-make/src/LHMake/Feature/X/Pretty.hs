{- |
Module      : LH.Feature.Pretty
Description : A pretty-printer for X.
Copyright   : (c) Hangil Kim, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
                  Kairon Johnson, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a pretty-printer for X.
-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Feature.Pretty (
    -- * Pretty-printing
    pprExpr
    ) where

import LH.Data.Fixity    (LHsFixity (..), LHsAssoc (..))
import LH.Feature.AbsSyn (fixityOf)

-------------------------------------------------------------------------------
-- Pretty-printers

-- | Pretty-prints an expression with a precedence y and a Boolean t.
--   y is the lowest operator precedence allowed without parentheses.
--   t = True if there is more text on the same line that a lambda, if, let, or case would otherwise extend across.
pprExprPrec :: Int -> Bool -> LHsExpr -> Text
pprExprPrec y t (LHsBin op e1 e2) =
    paren w $ hsep
        [ pprExprPrec (if a == AssocLeft  then q else q + 1) True (un e1)
        , pprBin (un op)
        , pprExprPrec (if a == AssocRight then q else q + 1) (t && not w) (un e2) ]
    where
        LHsFixity a q = fixityOf (un op)
        w = q < y
