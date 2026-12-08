{- |
Module      : LH.Feature.Pretty
Description : A pretty-printer for L.
Copyright   : (c) Hangil Kim, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
                  Kairon Johnson, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a pretty-printer for L.
-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Feature.Pretty (
    -- * Pretty-printing
    pprExpr,
    pprBin,
    pprPat,
    pprType
    ) where

import Data.Sequence (Seq)

-------------------------------------------------------------------------------
-- Helpers

-- | Separates a sequence of items with commas.
commaSep :: (a -> Text) -> Seq (L a) -> Text
commaSep f = sep ", " . map (f . un) . toList

-------------------------------------------------------------------------------
-- Pretty-printers

-- | Pretty-prints an expression with a precedence y and a Boolean t.
--   y is the lowest operator precedence allowed without parentheses.
--   t = True if there is more text on the same line that a lambda, if, let, or case would otherwise extend across.
pprExprPrec :: Int -> Bool -> LHsExpr -> Text
pprExprPrec _ _ (LHsList es)  = "[" <> commaSep pprExpr es <> "]"
pprExprPrec _ _ (LHsTuple es) = "(" <> commaSep pprExpr es <> ")"

-- | Pretty-prints a binary operator.
pprBin :: LHsBin -> Text
pprBin LHsListCons   = ":"
pprBin LHsListAppend = "++"
pprBin LHsListIndex  = "!!"

-- | Pretty-prints a pattern with a precedence y.
--   y = 11 when we're pretty-printing a constructor argument, 
--   y = 6 when we're to the left of a cons pattern,
--   y = 5 when we're to the right of a cons pattern,
--   and y = 0 otherwise.
pprPatPrec :: Int -> LHsPat -> Text
pprPatPrec _ (LHsPList ps)        = "[" <> commaSep pprPat ps <> "]"
pprPatPrec _ (LHsPTuple ps)       = "(" <> commaSep pprPat ps <> ")"
pprPatPrec y (LHsPListCons p1 p2) =
    paren (y > 5) (pprPatPrec 6 (un p1) <> " : " <> pprPatPrec 5 (un p2))

-- | Pretty-prints a type with a precedence y.
--   y = 2 when we're pretty-printing a type constructor argument,
--   y = 1 when we're to the left of '->',
--   and y = 0 otherwise.
pprTypePrec :: Int -> LHsType -> Text
pprTypePrec _ (LHsTyList t)   = "[" <> pprType (un t) <> "]"
pprTypePrec _ (LHsTyTuple ts) = "(" <> commaSep pprType ts <> ")"