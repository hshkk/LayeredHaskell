{- |
Module      : LH.Interpreter.Monad
Description : The interpreter monad.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides the interpreter monad for Layered Haskell.
-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
module LH.Interpreter.Monad (
    -- * The interpreter monad
    LHsInterp (..), runLHsInterp,
    -- ** Bindings
    ext, exts,
    -- ** Placeholders
    LHsInterpError (..)
    ) where

import Control.Monad.Except (MonadError)
import Control.Monad.State.Strict 
    (MonadState, modify, 
     StateT, evalStateT)

import Data.Sequence (Seq)

import qualified Data.Map as Map (empty, insert)

import LH.Feature.AbsSyn (Id, LHsVal, LHsEnv)

-- | A placeholder for interpreter errors.
newtype LHsInterpError = LHsInterpError ()

-- | The interpreter monad.
--
--   'LHsEnv', which comes from superimposed source files, maps variables ('Id') to values ('LHsVal').
newtype LHsInterp a = LHsInterp (StateT LHsEnv (Either LHsInterpError) a)
    deriving (Functor, Applicative, Monad, MonadState LHsEnv, MonadError LHsInterpError)

-- | Runs the interpreter monad.
runLHsInterp :: LHsInterp a -> Either LHsInterpError a
runLHsInterp (LHsInterp m) = 
    evalStateT m initEnv
    where
        initEnv = Map.empty

-- | Adds a binding to the environment.
ext :: (Id, LHsVal) -> LHsInterp ()
ext (x, v) = modify (Map.insert x v)

-- | Adds multiple bindings to the environment.
exts :: Seq (Id, LHsVal) -> LHsInterp ()
exts = mapM_ ext