{- |
Module      : LH.Feature.Pretty
Description : A pretty-printer for D.
Copyright   : (c) Hangil Kim, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
                  Kairon Johnson, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a pretty-printer for D.
-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Feature.Pretty (
    -- * Pretty-printing
    pprDecl,
    pprType
    ) where

-------------------------------------------------------------------------------
-- Pretty-printers

-- | Pretty-prints a declaration.
pprDecl :: LHsDecl -> Text
pprDecl (LHsData c xs cs) =
    hsep $ "data" : pprId c : map pprId (toList xs)
        ++ [ "= " <> sep " | " (map pprCon (toList cs)) | not (null cs) ]
    where pprCon (k, ts) = pprApp False (pprId k) (map (pprTypePrec 2 . un) (toList ts))
pprDecl (LHsType c xs t) =
    hsep $ "type" : pprId c : map pprId (toList xs) ++ ["=", pprType (un t)]

-- | Pretty-prints a pattern with a precedence y.
--   y = 11 when we're pretty-printing a constructor argument, 
--   y = 6 when we're to the left of a cons pattern,
--   y = 5 when we're to the right of a cons pattern,
--   and y = 0 otherwise.
pprPatPrec :: Int -> LHsPat -> Text
pprPatPrec y (LHsPCon c ps) =
    pprApp (y > 10) (pprId c) (map (pprPatPrec 11 . un) (toList ps))

-- | Pretty-prints a type with a precedence y.
--   y = 2 when we're pretty-printing a type constructor argument,
--   y = 1 when we're to the left of '->',
--   and y = 0 otherwise.
pprTypePrec :: Int -> LHsType -> Text
pprTypePrec y (LHsTyCon c ts)  =
    pprApp (y > 1) (pprId c) (map (pprTypePrec 2 . un) (toList ts))