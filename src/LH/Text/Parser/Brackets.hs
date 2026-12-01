{- |
Module      : LH.Text.Parser.Brackets
Description : Bracket types.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a number of definitions for identifying and pretty-printing brackets in the source.
The intention of this module is to improve error messages related to unclosed brackets.

As an example, consider the following (erroneous) program, assuming the feature providing list syntax is enabled.

@
f = 
    g [ [x,y]
      , [y,z]
      , [z]
      , []
      , []
@

By keeping track of a stack of unclosed brackets in the parser monad (see 'LH.Text.Parser.Monad.stBrack'), 
Layered Haskell can point back to the unclosed bracket in the definition of @f@ and provide an informative error message.

@
[T11] Syntax error
→ MismatchedBrackets.hs:2:7
  │
2 │       g [ [x,y]
  │ ┌───────^ this `[' is never closed
3 │ │       , [y,z]
4 │ │       , [z]
5 │ │       , []
6 │ │       , []
  │ └───────────^ something above this is incomplete
expected `]'
@
-}
module LH.Text.Parser.Brackets (
    -- * Brackets
    LHsBracket (..), LHsBracketType (..), 
    -- ** Identification
    -- | The following functions identify the bracket type corresponding to a token.
    openBracketType, closeBracketType, 
    -- ** Pretty-printing
    pprOpenBracketType, pprCloseBracketType
    ) where

import Data.Text (Text)

import qualified Data.Text as Text

import LH.Data.SrcLoc (LHsSpan)
import LH.Text.Token  
    (LHsToken 
        ( LHsTkLBrack, LHsTkRBrack
        , LHsTkLParen, LHsTkRParen))

-------------------------------------------------------------------------------
-- Brackets

-- | A bracket type.
data LHsBracketType 
    = BParen    -- ^ A parenthesis.
    | BBrack    -- ^ A square bracket.
    deriving Eq

-- | Pretty-prints the opening bracket corresponding to a 'LHsBracketType'.
pprOpenBracketType :: LHsBracketType -> Text
pprOpenBracketType BParen = Text.pack "("
pprOpenBracketType BBrack = Text.pack "["

-- | Pretty-prints the closing bracket corresponding to a 'LHsBracketType'.
pprCloseBracketType :: LHsBracketType -> Text
pprCloseBracketType BParen = Text.pack ")"
pprCloseBracketType BBrack = Text.pack "]"

-- | A bracket paired with the position at which it was pushed onto the stack.
data LHsBracket = LHsBracket !LHsBracketType !LHsSpan

-- | Identifies which type of bracket a token opens, if any.
--
-- ==== __Example__
--
-- >>> openBracketType LHsTkLParen
-- Just BParen
openBracketType :: LHsToken -> Maybe LHsBracketType
openBracketType LHsTkLParen = Just BParen
openBracketType LHsTkLBrack = Just BBrack
openBracketType _           = Nothing

-- | Identifies which type of bracket a token closes, if any.
--
-- ==== __Example__
--
-- >>> closeBracketType LHsTkRParen
-- Just BParen
closeBracketType :: LHsToken -> Maybe LHsBracketType
closeBracketType LHsTkRParen = Just BParen
closeBracketType LHsTkRBrack = Just BBrack
closeBracketType _           = Nothing