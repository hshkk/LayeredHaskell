{
{- |
Module      : LH.Feature.Parser
Description : The parser for E.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a parser for Layered Haskell programs with E enabled.
-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_HADDOCK hide #-}
module LH.Feature.Parser (
    -- * Parsing
    parseProgram, parsePartialProgram
    ) where

import Control.Monad.Except (throwError)
import Control.Monad.State.Strict (get)

import Data.Char     (isSpace)
import Data.Sequence (Seq, (|>), (<|))
import Data.Text     (Text)

import qualified Data.Sequence as Seq
import qualified Data.Text     as Text

import LH.Data.Error          (Label)
import LH.Data.SrcLoc
import LH.Feature.AbsSyn
import LH.Text.Lexer
import LH.Text.Parser.Error   (LHsTextError(ParseError, PossibleEq), prevLabel)
import LH.Text.Parser.ExpList (HappyExpList, toPhrases)
import LH.Text.Parser.Monad
import LH.Text.Pretty         ((<+>), quotes)
import LH.Text.Token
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
    var   { LHsLexeme _ (LHsTkVar _)    }
    con   { LHsLexeme _ (LHsTkCon _)    }
    'let' { LHsLexeme _ LHsTkLet        }
    'in'  { LHsLexeme _ LHsTkIn         }
    '='   { LHsLexeme _ LHsTkEq         }
    '::'  { LHsLexeme _ LHsTkColonColon }
    '('   { LHsLexeme _ LHsTkLParen     }
    ')'   { LHsLexeme _ LHsTkRParen     }
    OPEN  { LHsLexeme _ LHsTkVOpen      }
    SEMI  { LHsLexeme _ LHsTkVSemi      }
    CLOSE { LHsLexeme _ LHsTkVClose     }

%right 'in'

%%

-------------------------------------------------------------------------------
-- Rules

-- A block of declarations, which also serves as a program.
Block :: { Seq (L LHsDecl) }
    : OPEN Decls End           { $2 }

-- A block of declarations in let expressions.
LetBlock :: { Seq (L LHsDecl) }
    : OPEN LetDecls End        { $2 }

-- The end of a block.
-- Outside of a virtual closing brace, a parse error can also end a block!
End :: { () }
    : CLOSE                    { () }
    | error                    {% popLayout }

-------------------------------------------------------------------------------
-- Declarations

-- A sequence of declarations (separated by virtual semicolons).
Decls :: { Seq (L LHsDecl) }
    : {- ε -}                  { Seq.empty }
    | Decl                     { Seq.singleton $1 }
    | Decls SEMI               { $1 }
    | Decls SEMI Decl          { $1 |> $3 }

-- A non-empty sequence of function declarations or type signatures (separated by virtual semicolons).
-- As one could surmise from the name of the nonterminal, these are used only in let expressions.
LetDecls :: { Seq (L LHsDecl) }
    : FunSig                   { Seq.singleton $1 }
    | LetDecls SEMI            { $1 }
    | LetDecls SEMI FunSig     { $1 |> $3 }

-- A single declaration.
Decl :: { L LHsDecl }
    : FunSig                   { $1 }

-- A function declaration or a type signature.
FunSig :: { L LHsDecl }
    : var Pats '=' Expr        { L ($1><$4) (LHsEqn (ident $1) $2 $4) }
    | var '::' Type            { L ($1><$3) (LHsSig (ident $1) $3) }

-------------------------------------------------------------------------------
-- Expressions

Expr :: { L LHsExpr }
    : 'let' LetBlock 'in' Expr { L ($1><$4) (LHsLet $2 $4) }
    | App                      { $1 }

App :: { L LHsExpr }
    : App Atom                 { L ($1><$2) (LHsApp $1 $2) }
    | Atom                     { $1 }

Atom :: { L LHsExpr }
    : var                      { L (toSpan $1) (LHsVar (ident $1)) }
    | con                      { L (toSpan $1) (LHsCon (ident $1)) }
    | '(' Expr ')'             { L ($1><$3) (un $2) }

-------------------------------------------------------------------------------
-- Patterns

-- A sequence of patterns (separated by juxtaposition).
-- E contains no patterns, so this rule is empty.
Pats :: { Seq (L LHsPat) }
    : {- ε -}                  { Seq.empty }

Pat :: { L LHsPat }
    : PatCon                   { $1 }

PatCon :: { L LHsPat }
    : PatAtom                  { $1 }

PatApp :: { L (Seq (L LHsPat)) }
    : PatAtom Pats             { L ($1 ><* $2) ($1 <| $2) }

PatAtom :: { L LHsPat }
    : '(' Pat ')'              { L ($1 >< $3) (un $2) }

-------------------------------------------------------------------------------
-- Types
--
-- The following rules are intentionally non-terminating, since E has no meaningful types.

Type :: { L LHsType }
    : TyApp                    { $1 }

TyApp :: { L LHsType }
    : TyAtom                   { $1 }

TyAtom :: { L LHsType }
    : '(' Type ')'             { L ($1 >< $3) (un $2) }

{
-- | Gives the parser the next token. 
lexer :: (LHsLexeme -> LHsParser a) -> LHsParser a
lexer f = scanToken >>= f

-- | Parses a program, producing a sequence of declarations ('LHsDecl').
parseProgram :: Text -> Either LHsTextError (Seq (L LHsDecl))
parseProgram = runLHsParser (beginProgram >> program)

-- | Parses a partial program, producing a prefix of syntactically correct declarations ('LHsDecl').
parsePartialProgram :: Text -> Seq (L LHsDecl)
parsePartialProgram src =
    case parseProgram src of
        -- If the parser succeeds, we can produce the program in its entirety.
        Right decls -> decls
        -- If the parser emits a syntax error, we can pick out the troublesome line and remove everything after it.
        Left (ParseError (LHsSpan (LHsPos l _) _) _ _ _) ->
            let lns = Text.lines src
                -- The line where the erroneous declaration begins.
                -- We'll drop everything that follows it.
                rmv = last (0 : [ i | (i, ln) <- zip [0..] (take l lns)
                                    , not (Text.null ln)
                                    , not (isSpace (Text.head ln)) ])
            in if rmv == 0 then Seq.empty else parsePartialProgram (Text.unlines (take rmv lns))
            -- We perform a recursive call in case removing lines leads to another parse error.
            -- This would happen in a case like the following.
            --
            -- > g = let x = y
            -- > in x
            --
            -- rmv would drop `in x', but the remaining portion of `g' is syntactically incorrect.
            -- So, we invoke parsePartialProgram again to drop the definition of `g' as well!
        -- Otherwise, we produce the empty sequence.
        Left _ -> Seq.empty

-- | Reports a token that the parser didn't expect.
parseError :: LHsLexeme -> HappyExpList -> LHsParser a
parseError (LHsLexeme sp tok) exs = do
    st <- get
    let brs = stBrack st
    let nv  = stNVirt st
    -- If the unexpected token is an equals, and '==' is possible as an alternative, 
    -- we emit PossibleEq instead of ParseError.
    if tok == LHsTkEq && "'=='" `elem` exs
    then throwError (PossibleEq sp (toPhrases tok exs))
    else throwError (ParseError sp tok (prevLabel tok brs nv) (toPhrases tok exs))

-- | Parses an identifier.
ident :: LHsLexeme -> Id
ident (LHsLexeme sp (LHsTkVar x)) = L sp x
ident (LHsLexeme sp (LHsTkCon c)) = L sp c
-- The below case will never happen.
ident _ = undefined
}
