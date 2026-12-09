{- |
Module      : LH.Feature.Pretty
Description : A pretty-printer for E.
Copyright   : (c) Hangil Kim, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
                  Kairon Johnson, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a pretty-printer for E.
-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_HADDOCK hide       #-}
module LH.Feature.Pretty (
    -- * Pretty-printing
    pprProg, pprDecl, 
    pprExpr, pprVal,
    pprPat,
    pprType
    ) where

import Data.Foldable      (toList)
import Data.Text          (Text)

import qualified Data.Text as Text

import LH.Data.SrcLoc     (L (un))
import LH.Feature.AbsSyn
import LH.Text.Pretty     ((<+>))

-------------------------------------------------------------------------------
-- Helpers

-- | Conditionally parenthesizes text.
paren :: Bool -> Text -> Text
paren True  t = "(" <> t <> ")"
paren False t = t

-- | Joins a list of Text values by appending a space to each element.
hsep :: [Text] -> Text
hsep = Text.unwords

-- | Joins a list of Text values by appending a newline to each element.
--   This isn't the same as Text.unlines, since vsep won't append a newline to the last element.
vsep :: [Text] -> Text
vsep = sep "\n"

-- | Joins a list of Text values by appending a given separator to each element.
sep :: Text -> [Text] -> Text
sep = Text.intercalate

-- | Indents every line of a (possibly multi-line) text.
indent :: Int -> Text -> Text
indent n = vsep . map (Text.replicate n " " <>) . Text.splitOn "\n"

-- | Pretty-prints an identifier.
pprId :: Id -> Text
pprId = un

-- | Conditionally parenthesizes a lambda, if, let, or case.
pprOpen :: Int -> Bool -> Text -> Text
pprOpen y t = paren (t || y > 10)

-- | Pretty-prints a function applied to its arguments. 
--   The first argument indicates whether the application should be parenthesized.
pprApp :: Bool -> Text -> [Text] -> Text
pprApp _ f [] = f
pprApp p f xs = paren p (hsep (f:xs))

-------------------------------------------------------------------------------
-- Pretty-printers

-- | Pretty-prints a program.
pprProg :: LHsProg -> Text
pprProg ds = vsep $ map (pprDecl . un) (toList ds)

-- | Pretty-prints a declaration.
pprDecl :: LHsDecl -> Text
pprDecl (LHsEqn x ps e) =
    hsep $ pprId x : map (const "") (toList ps) ++ ["=", pprExpr (un e)]
pprDecl (LHsSig x t) = pprId x <+> "::" <+> pprType (un t)

-- | Pretty-prints an expression.
pprExpr :: LHsExpr -> Text
pprExpr = pprExprPrec 0 False

-- | Pretty-prints an expression with a precedence y and a Boolean t.
--   y is the lowest operator precedence allowed without parentheses.
--   t = True if there is more text on the same line that a lambda, if, let, or case would otherwise extend across.
pprExprPrec :: Int -> Bool -> LHsExpr -> Text
pprExprPrec y _ (LHsApp e1 e2) =
    paren (y > 10) (pprExprPrec 10 True (un e1) <+> pprExprPrec 11 True (un e2))
pprExprPrec _ _ (LHsVar x)     = pprId x
pprExprPrec _ _ (LHsCon c)     = pprId c
pprExprPrec y t (LHsLet ds e)  =
    pprOpen y t $ vsep $
        "let" : map (indent 4 . pprDecl . un) (toList ds) ++ [indent 2 ("in" <+> pprExpr (un e))]

-- | Pretty-prints a value.
pprVal :: LHsVal -> Text
pprVal = pprValPrec 0

-- | Pretty-prints a value with a precedence y.
--   y = 11 when we're pretty-printing a constructor argument, otherwise y = 0.
--
--   Closures are pretty-printed as "<function>".
pprValPrec :: Int -> LHsVal -> Text
pprValPrec y (LHsVCon c vs) = pprApp (y > 10) (pprId c) (map (pprValPrec 11) (toList vs))
pprValPrec _ (LHsClos _ _)  = "<function>"

-- | Pretty-prints a pattern.
pprPat :: LHsPat -> Text
pprPat = pprPatPrec 0

-- | Pretty-prints a type.
pprType :: LHsType -> Text
pprType = pprTypePrec 0

-- | Pretty-prints a type with a precedence y.
--   y = 2 when we're pretty-printing a type constructor argument,
--   y = 1 when we're to the left of '->',
--   and y = 0 otherwise.
pprTypePrec :: Int -> LHsType -> Text
-- There is no implementation here, since E doesn't provide any types!
-- It's instead given by B or D.