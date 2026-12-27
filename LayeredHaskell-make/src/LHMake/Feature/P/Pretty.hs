{- |
Module      : LH.Feature.Pretty
Description : A pretty-printer for P.
Copyright   : (c) Hangil Kim, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
                  Kairon Johnson, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a pretty-printer for P.
-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Feature.Pretty (
    -- * Pretty-printing
    pprType
    ) where

-------------------------------------------------------------------------------
-- Pretty-printers

-- | Pretty-prints a type with a precedence y.
--   y = 2 when we're pretty-printing a type constructor argument,
--   y = 1 when we're to the left of '->',
--   and y = 0 otherwise.
pprTypePrec :: Int -> LHsType -> Text
pprTypePrec _ (LHsTyVar x) = pprId x