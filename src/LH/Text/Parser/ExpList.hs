{- |
Module      : LH.Text.Parser.ExpList
Description : Lists of expected tokens.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a definition for rewriting lists of expected tokens (as produced by Happy's @%error.expected@ directive)
into lists of friendlier phrases.
-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Text.Parser.ExpList (
    -- * Lists of expected tokens
    toPhrases, toPhrase,
    -- ** Layered Haskell
    -- | Layered Haskell represents phrases as 'Text' values.
    Exp, ExpList,
    -- ** Happy
    -- | Happy represents expected tokens as strings.
    HappyExp, HappyExpList
    ) where

import Data.List (nub)
import Data.Text (Text)

import qualified Data.Text as Text (dropAround, pack)

import LH.Text.Pretty     (quotes)
import LH.Text.Token      (LHsToken, isVirtual)
import LH.Text.Token.Read (isTextOperator)

-- | A single expected token produced by Happy.
type HappyExp = String

-- | A list of expected tokens produced by Happy.
type HappyExpList = [String]

-- | A single phrase standing in for a expected token.
type Exp = Text

-- | A list of phrases standing in for a list of expected tokens.
type ExpList = [Text]

-- | Rewrites a list of expected tokens as a list of friendlier phrases.
--
--   The following rewrite rules are applied.
--
--       * If the number of non-virtual tokens in the 'HappyExpList' exceeds 4, the entire list is dropped.
--         This avoids long lists, which might obfuscate the source of the error.
--       * If the 'HappyExpList' contains a virtual semicolon (@SEMI@) or a virtual closing brace (@CLOSE@) and
--         the unexpected token is virtual (the first argument), @"the end of the definition"@ is added to the resulting 'ExpList'.
--       * Otherwise, all non-virtual tokens are rewritten via 'toPhrase' and added to the resulting 'ExpList'.
toPhrases :: LHsToken      -- ^ An unexpected token.
          -> HappyExpList 
          -> ExpList
toPhrases tok exs
    -- If there are more than 4 expected tokens, remove the list entirely (to avoid an unnecessarily long list).
    | length nvirt > 4 = []
    -- If the list of expected tokens contains a SEMI or a CLOSE and the unexpected token is virtual,
    -- we add "the end of the definition" to the list of phrases.
    | semiOrClose && isVirtual tok = nvirt ++ ["the end of the definition"]
    -- Otherwise, we produce just the list of expected non-virtual tokens.
    | otherwise = nvirt
    where
        -- A predicate for whether any one of the expected tokens was SEMI or CLOSE.
        semiOrClose = any (`elem` ["SEMI", "CLOSE"]) exs
        -- A list of expected non-virtual tokens.
        -- Since an operator only indicates whether an expression could continue, 
        -- we'll opt to hide it from the expected token list when something more specific is expected.
        nvirt   = dropOperators $ nub [toPhrase ex | ex <- exs, ex `notElem` ["OPEN", "SEMI", "CLOSE"]]
        dropOperators ps = case filter (/= "an operator") ps of
            [] -> ps
            qs -> qs

-- | Rewrites an expected token as a friendly phrase.
--
--       * Binary operators are rewritten as @"an operator"@.
--       * Variables are rewritten as @"a variable"@.
--       * Constructors are rewritten as @"a constructor"@.
--       * Integers are rewritten as @"an integer"@.
--       * Everything else is kept as is.
toPhrase :: HappyExp -> Exp
toPhrase ex' = 
    -- Removes any surrounding single quotes. (Happy includes these, e.g., the terminal '=='.)
    let ex = (Text.dropAround (== '\'') . Text.pack) ex' in
    case ex of
        -- We'll briefly apply the lexer to determine whether `ex' is an operator.
        _ | isTextOperator ex -> "an operator"
          | ex == "var"       -> "a variable"
          | ex == "con"       -> "a constructor"
          | ex == "int"       -> "an integer"
          | otherwise         -> quotes ex