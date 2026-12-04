{- |
Module      : LH.Text.Token.Read
Description : Reading 'Data.Text' values into tokens.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a number of convenient definitions for reading 'Data.Text' values into tokens.
-}
module LH.Text.Token.Read (
    -- * Reading tokens
    readTokenWithPred,
    -- ** Properties
    isTextKeyword, isTextOperator
    ) where

import Data.Text      (Text)

import LH.Data.SrcLoc (LHsLexeme (..))
import LH.Text.Lexer  (scanTokens)
import LH.Text.Token  (LHsToken, isKeyword, isOperator)

-- | Attempts to read a /single/ token from a string and checks it against a predicate.
--
--   The intended use of this function is to apply the predicates defined within the "LH.Text.Token" module,
--   such as 'LH.Text.Token.isKeyword' or 'LH.Text.Token.isOperator'. This module provides definitions for these
--   in the form of 'isTextKeyword' and 'isTextOperator'.
readTokenWithPred :: Text             
                  -> (LHsToken -> Bool)  -- ^ A predicate.
                  -> Bool
readTokenWithPred s p 
    | Right [LHsLexeme _ tok] <- scanTokens s = p tok
    | otherwise = False

-- | Is a given 'Text' value a keyword?
isTextKeyword :: Text -> Bool
isTextKeyword = flip readTokenWithPred isKeyword

-- | Is a given 'Text' value an operator?
isTextOperator :: Text -> Bool
isTextOperator = flip readTokenWithPred isOperator