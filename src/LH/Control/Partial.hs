{- |
Module      : LH.Control.Partial
Description : Partial execution of language phases.
Copyright   : (c) Hangil Kim, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
                  Kairon Johnson, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides an interface for /partially/ executing language phases (parsing, typechecking, etc.),
that is, up to a prefix of the input. Partial execution of phases provided by the uppermost layer allows 
arbitrary errors to be classified as layer-specific errors.
-}
module LH.Control.Partial (
    -- * Partial execution
    Partial (..), 
    runPartial, runPartial',
    -- ** Prefix extraction
    prefixOf,
    -- * Layer-specific errors
    Layered (..), triage
    ) where

import LH.Data.SrcLoc (Spannable (..))

-- | Represents the outcome of running the parser, typechecker, and interpreter (which we'll succinctly call a /phase/) in a way that can stop midway.
--
--   'Partial' is isomorphic to @'Either' ('Maybe' res, err) res@.
data Partial err res
    = Okay res
        -- ^ The phase accepted the entirety of the input.
    | Fail (Maybe res) err
        -- ^ The phase stopped midway with an error. The first argument contains the maximal acceptable prefix of the input.
        --   If the prefix is 'Nothing', then no prefix of the input was acceptable, not even an empty one!
    deriving (Eq, Show, Read)

-- | Runs a phase over a list of "things" (i.e., meaningful sections of the input, like a declaration), 
--   stopping at the first one that causes an error. 'runPartial' is lazy in the state. 
--
--   Note that even if the result is a 'Fail', there will always be a maximal acceptable prefix of the input (the extreme case being when the prefix is none of the input).
--   So, its first argument will always be a 'Just'; in the extreme case the result of 'runPartial' is @'Fail' ('Just' st) err@, where @st@ is the initial state.
--   
--   'runPartial' is actually quite similar to 'foldl'. (Hence the 'Foldable' instance.) 
--   Instead of collapsing everything as 'foldl' does, 'runPartial' collapses a prefix of the input including a potential error.
--
--   ====__Example__
--
--   The following toy program sums only positive integers from a list of integers.
--   'runPartial' allows a partial result to be produced if the input list contains a negative integer.
--
-- @
-- import "Control.Monad.Except"       ('Control.Monad.Except.throwError')
-- import "Control.Monad.State.Strict" ('Control.Monad.State.Strict.StateT', 'Control.Monad.State.Strict.execStateT', 'Control.Monad.State.Strict.modify')
-- import "LH.Control.Partial"         ('Partial', 'runPartial')
--
-- addPositive :: 'Int' -> 'Control.Monad.State.Strict.StateT' 'Int' ('Either' 'String') ()
-- addPositive n
--    | n < 0     = 'Control.Monad.Except.throwError' ("negative: " ++ 'show' n)
--    | otherwise = 'Control.Monad.State.Strict.modify' (+ n)
--
-- runPositiveSum :: ['Int'] -> 'Partial' 'String' 'Int'
-- runPositiveSum = 'runPartial' (\\n total -> 'Control.Monad.State.Strict.execStateT' (addPositive n) total) 0
-- @
--
--   The following describe outputs of @runPositiveSum@ on some inputs.
--
-- @
-- runPositiveSum [1, 2,  3]    == 'Okay' 6
-- runPositiveSum [1, 2, -3, 4] == 'Fail' ('Just' 3) "negative: -3"
-- runPositiveSum []            == 'Okay' 0
-- runPositiveSum [-1]          == 'Fail' ('Just' 0) "negative: -1"
-- @
runPartial :: Foldable t
           => (a -> res -> Either err res)  -- ^ A phase.
           -> res                           -- ^ The state passed from one "thing" to the next.    
           -> t a                           -- ^ A set of "things".
           -> Partial err res
runPartial p st t = foldr k Okay t st
    where
        k x f r = case p x r of
            Right s -> f s
            Left  e -> Fail (Just r) e

-- | A strict variant of 'runPartial'.
runPartial' :: Foldable t
            => (a -> res -> Either err res)  -- ^ A phase.
            -> res                           -- ^ The state passed from one "thing" to the next.    
            -> t a                           -- ^ A set of "things".
            -> Partial err res
runPartial' p st t = foldr k Okay t st
    where
        k x f r = case p x r of
            Right s -> s `seq` f s
            Left  e -> Fail (Just r) e

-- | Extracts the prefix contained within a 'Partial' value.
prefixOf :: Partial err res -> Maybe res
prefixOf (Okay res)   = Just res
prefixOf (Fail pfx _) = pfx

-- | An error that can be incurred due to disabled features.
--   This is decided by running the corresponding phase on the uppermost layer.
--
--   'Layered' takes two type parameters. @err@ represents an error type shared by the current and uppermost layer,
--   while @upp@ represents the output type of the phase executed by the uppermost layer.
data Layered err upp
    = LayerError err (Partial err upp)
        -- ^ A 'LayerError' is emitted when the current layer rejects the input, but the uppermost
        --   layer was able to get past that point. The fact that the uppermost layer can either succeed
        --   on the remaining input or error at some later point is captured by the second argument.
    | Error err
        -- ^ A simple 'Error' is emitted if the uppermost layer fails at the same point as the current layer
        --   (or earlier, but impossibly so). This means that the input is invalid regardless of the current layer.
    deriving (Eq, Show, Read)

instance Spannable err => Spannable (Layered err upp) where
    toSpan (LayerError err _) = toSpan err
    toSpan (Error err)        = toSpan err

-- | Executes a phase in the current layer. 
--   If it fails, then the phase is executed in the uppermost layer to decide what kind of failure occurred.
--   Since 'LayerError' depends on the uppermost layer getting past the point of error in the current layer,
--   'triage' takes a function deciding that (since the notion of "past" might differ across phases).
--   
--   'triage' operates under the assumption that the uppermost layer never fails earlier than the current layer.
--   If that assumption is false, then some 'LayerError's might be misreported as 'Error's.
triage :: (err -> err -> Maybe err) -- ^ A function @f@ determining whether the uppermost layer got past the current layer's error.
                                    --
                                    --   @f err uppErr@ should more or less yield @'Just' uppErr@ if @uppErr@ occurs after @err@.
       -> Partial err lyr
       -> Partial err upp
       -> Partial (Layered err upp) lyr
triage _ (Okay res) _ = Okay res
triage after (Fail pfx err) upp = Fail pfx $ case upp of
    Okay _ -> LayerError err upp
    Fail uppPfx uppErr -> case after err uppErr of
        Just uppErr' -> LayerError err (Fail uppPfx uppErr')
        Nothing      -> Error err
