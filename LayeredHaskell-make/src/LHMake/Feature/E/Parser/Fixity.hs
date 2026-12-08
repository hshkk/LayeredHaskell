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
module LH.Feature.Parser.Fixity () where

-- By default, this module contains nothing.
-- It does have to exist here, as it's listed as a module in LayeredHaskell.cabal.