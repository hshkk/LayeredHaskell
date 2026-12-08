{- |
Module      : LH.Feature.Parser.Fixity
Description : Precedence resolution.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a precedence climbing algorithm for parsing infix and prefix operators.
-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Feature.Parser.Fixity (
    -- * Operands and operators
    LHsOpThing (..),
    -- * Precedence resolution
    resolve
    ) where

import LH.Feature.AbsSyn    (LHsExpr (LHsNeg))
import LH.Text.Parser.Error (LHsTextError (NegPrec))

-- | An intermediate internal representation of operands and operators.
data LHsOpThing = LHsTNeg LHsLexeme 

-- | The state of the operator context is a sum type of binary and prefix operators.
data LHsOpState = LHsSNeg LHsSpan

-- | Converts the state of the operator context to a span and a pretty-printed operator.
opState :: LHsOpState -> (LHsSpan, Maybe Text)
opState (LHsSNeg sp) = (sp, Nothing)

-- | The operator precedence for prefix negation.
negPrec :: Int
negPrec = 6

-- | The operator context for prefix negation.
negOpContext :: LHsLexeme -> LHsOpContext
negOpContext m = LHsOpContext (LHsFixity AssocLeft negPrec) (LHsSNeg (toSpan m))

-- | Parses a prefix operator. By default, this doesn't do anything meaningful.
pre :: LHsOpContext -> [LHsOpThing] -> LHsParser (L LHsExpr, [LHsOpThing])
pre ctx@(LHsOpContext (LHsFixity _ p) op) (LHsTNeg m : ts)
    | p >= negPrec = 
        let (sp, t) = opState op
        in throwError (NegPrec sp (toSpan m) t)
    | otherwise    = do 
        (e, ts') <- pre (negOpContext m) ts
        bin ctx (L (m >< e) (LHsNeg e)) ts'
-- The following case should never occur by definition of the grammar.
pre _ _ = undefined