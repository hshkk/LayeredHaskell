{
{- |
Module      : LH.Feature.Parser
Description : The parser for C.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a parser for Layered Haskell programs with C enabled.
-}
module LH.Feature.Parser (
    -- * Parsing
    parseProgram
    ) where
}

%name program Block

%tokentype { LHsLexeme }
%monad     { LHsParser }
%lexer     { lexer } { LHsLexeme _ LHsTkEOF }
%error     { parseError }
%error.expected

-- There must be no shift/reduce conflicts. 
%expect 0

%token
    'case' { LHsLexeme _ LHsTkCase }
    'of'   { LHsLexeme _ LHsTkOf   }

%%

-------------------------------------------------------------------------------
-- Rules

-------------------------------------------------------------------------------
-- Expressions

Infix :: { [LHsOpThing] }
    : Case Bin Infix        { LHsTOperand $1 : LHsTBin $2 : $3 }

LExpr :: { L LHsExpr }
    : Case                  { $1 }

Case :: { L LHsExpr }
    : 'case' Expr 'of' OPEN CaseAlt CaseAlts End 
                            { let alts = $5 <| $6 in L ($1 ><* fmap snd alts) (LHsCase $2 alts) }


CaseAlts :: { Seq LHsAlt }
    : SEMI CaseAlt CaseAlts { $2 <| $3 }
    | {- ε -}               { Seq.empty }

CaseAlt :: { LHsAlt }
    : Pat '->' Expr         { ($1, $3) }
