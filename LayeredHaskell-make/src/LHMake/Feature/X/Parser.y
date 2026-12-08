{
{- |
Module      : LH.Feature.Parser
Description : The parser for X.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a parser for Layered Haskell programs with X enabled.
-}
module LH.Feature.Parser (
    -- * Parsing
    parseProgram
    ) where

import LH.Feature.Parser.Fixity (LHsOpThing (..), resolve)
}

%name program Block

%tokentype { LHsLexeme }
%monad     { LHsParser }
%lexer     { lexer } { LHsLexeme _ LHsTkEOF }
%error     { parseError }
%error.expected

-- There must be no shift/reduce conflicts. 
%expect 0

%%

-------------------------------------------------------------------------------
-- Rules

-------------------------------------------------------------------------------
-- Expressions

Expr :: { L LHsExpr }
    : Infix                    {% resolve $1 }

-- This nonterminal is overridden whenever infix operators are enabled.
Infix :: { [LHsOpThing] }
    : LExpr                    { [LHsTOperand $1] }
    | App Bin Infix            { LHsTOperand $1 : LHsTBin $2 : $3 }

-- Bin :: { L LHsBin }
-- ^^^ The Bin nonterminal should be defined for any feature providing infix operators.

{
bin :: LHsLexeme -> LHsBin -> L LHsBin
bin (LHsLexeme sp _) = L sp
}