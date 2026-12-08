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
{-# OPTIONS_HADDOCK hide #-}
module LH.Feature.Parser.Fixity (
    -- * Operands and operators
    LHsOpThing (..),
    -- * Precedence resolution
    resolve
    ) where

import Control.Monad.Except (throwError)
import Data.Text            (Text)

import LH.Data.Fixity       (LHsFixity (..), LHsAssoc (..))
import LH.Data.SrcLoc
import LH.Feature.AbsSyn    (fixityOf, LHsExpr (LHsBin), LHsBin (..)) 
import LH.Feature.Pretty    (pprBin)
import LH.Text.Parser.Error (LHsTextError (OpPrec))
import LH.Text.Parser.Monad (LHsParser)

-- | An intermediate internal representation of operands and operators.
data LHsOpThing
    = LHsTOperand (L LHsExpr) 
    | LHsTBin (L LHsBin)

-- | An operator context contains the operator "enclosing" the expression being parsed.
data LHsOpContext = LHsOpContext LHsFixity LHsOpState

-- | The state of the operator context is a sum type of binary and prefix operators.
data LHsOpState = LHsSNone | LHsSBin LHsSpan Text

-- | Converts the state of the operator context to a span and a pretty-printed operator.
opState :: LHsOpState -> (LHsSpan, Maybe Text)
opState (LHsSBin sp t) = (sp, Just t)
-- The following case should never occur by definition of precedence climbing.
opState LHsSNone = undefined

-- | The initial operator context.
initOpContext :: LHsOpContext
initOpContext = LHsOpContext (LHsFixity AssocNone (-1)) LHsSNone

-- | Constructs an expression from a list of LHsOpThings.
resolve :: [LHsOpThing] -> LHsParser (L LHsExpr)
resolve = fmap fst . pre initOpContext

-- A feature providing infix operators is expected to define a map fixityOf :: LHsBin -> LHsFixity in AbsSyn.hs.

-- | Parses a prefix operator. By default, this doesn't do anything meaningful.
pre :: LHsOpContext -> [LHsOpThing] -> LHsParser (L LHsExpr, [LHsOpThing])
pre ctx (LHsTOperand e : ts) = bin ctx e ts
-- The following case should never occur by definition of the grammar.
pre _ _ = undefined

-- | Parses an infix operator.
bin :: LHsOpContext -> L LHsExpr -> [LHsOpThing] -> LHsParser (L LHsExpr, [LHsOpThing])
bin _ e1 [] = return (e1, [])
bin ctx@(LHsOpContext (LHsFixity a p) op) e1 ts@(LHsTBin op' : ts') =
    case compare p p' of
        GT -> return (e1, ts)
        LT -> rotate
        EQ | a == a', a == AssocLeft  -> return (e1, ts)
           | a == a', a == AssocRight -> rotate
           | otherwise -> 
               let (sp, t) = opState op
               in throwError (OpPrec (sp, t, a) (toSpan op', pprBin (un op'), a'))
    where
        LHsFixity a' p' = fixityOf (un op')
        rotate = do
            (e2, ts'') <- 
                pre (LHsOpContext (LHsFixity a' p') (LHsSBin (toSpan op') (pprBin (un op')))) ts'
            bin ctx (L (e1 >< e2) (LHsBin op' e1 e2)) ts''
-- The following case should never occur by definition of the grammar.
bin _ _ _ = undefined
