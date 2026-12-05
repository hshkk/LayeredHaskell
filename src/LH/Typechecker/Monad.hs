{- |
Module      : LH.Typechecker.Monad
Description : The typechecker monad.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides the typechecker monad for Layered Haskell.
-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
module LH.Typechecker.Monad (
    -- * The typechecker monad
    LHsTC (..), runLHsTC,
    -- ** Bindings
    ext, exts,
    -- ** Placeholders
    LHsTCError (..)
    ) where

import Control.Monad.Except (MonadError)
import Control.Monad.State.Strict 
    (MonadState, modify, 
     StateT, evalStateT)

import Data.Sequence (Seq)

import qualified Data.Map as Map (empty, insert)

import LH.Feature.AbsSyn (Id, LHsType, LHsTEnv)

-- | A placeholder for typechecker errors.
newtype LHsTCError = LHsTCError ()

-- | The typechecker monad.
--
--   'LHsTEnv', which comes from superimposed source files, maps variables ('Id') to types ('LHsType').
newtype LHsTC a = LHsTC (StateT LHsTEnv (Either LHsTCError) a)
    deriving (Functor, Applicative, Monad, MonadState LHsTEnv, MonadError LHsTCError)

-- | Runs the typechecker monad.
runLHsTC :: LHsTC a -> Either LHsTCError a
runLHsTC (LHsTC m) = 
    evalStateT m initEnv
    where
        initEnv = Map.empty

-- | Adds a binding to the type environment.
ext :: (Id, LHsType) -> LHsTC ()
ext (x, v) = modify (Map.insert x v)

-- | Adds multiple bindings to the type environment.
exts :: Seq (Id, LHsType) -> LHsTC ()
exts = mapM_ ext