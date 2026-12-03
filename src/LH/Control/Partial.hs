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
    Partial(..), runPartial,
    -- ** Conversions
    toEither, prefixOf,
    -- * Results
    Result(..), triage
    ) where

-- | Represents the outcome of running the parser, typechecker, and interpreter (which we'll succinctly call a /phase/) /in a way that can stop midway/.
--
--   'Partial' can be interpreted as the 'Either' datatype where the 'Left' ('Fail') constructor also
--   keeps around whatever was accepted before the failure (which we call the /prefix/). It's important for the fields to be lazy,
--   since the prefix can be expensive to compute.
data Partial err res
    = Okay res
        -- ^ The phase accepted the entirety of the input.
    | Fail (Maybe res) err
        -- ^ The phase stopped midway with an error. The first argument contains the maximal acceptable prefix.
        --   If the prefix is 'Nothing', then no prefix of the input was acceptable, not even an empty one!
    deriving (Eq, Show)

-- | Runs a phase over a list of "things" (i.e., meaningful sections of the input, like a declaration), 
--   stopping at the first one that causes an error.
runPartial :: (a -> res -> Either err res) -> res -> [a] -> Partial err res
runPartial step = go
    where
        go r []     = Okay r
        go r (t:ts) = case step t r of
            Right s -> go s ts
            Left  e -> Fail (Just r) e

-- | Converts a 'Partial' value into an 'Either' value in the expected way.
toEither :: Partial err res -> Either err res
toEither (Okay res)   = Right res
toEither (Fail _ err) = Left err

-- | Extracts the prefix contained within a 'Partial' value.
prefixOf :: Partial err res -> Maybe res
prefixOf (Okay res)   = Just res
prefixOf (Fail pfx _) = pfx

-- | A categorization of results. 
--
--   'Result' takes an error type @err@, the output type @lyr@ of a phase in the current layer, 
--   and the output type @upp@ of the same phase in the uppermost layer.
data Result err lyr upp
    = Accepted    lyr
        -- ^ The current layer accepted the entirety of the input.
    | LayerError  err
        -- ^ The current layer stopped midway with an error, but the uppermost layer accepted the entirety of the input.
        --   That means that the source of the error was some kind of disabled feature.
    | Error err (Maybe upp)
        -- ^ Both the current and uppermost layer stopped midway with an error, so the input must be wrong in some way.
        --   The error passed into 'Error' is the error emitted by the uppermost layer, alongisde the maximal acceptable prefix
        --   as decided by the uppermost layer.
    deriving (Eq, Show)

-- | Executes a phase in the current layer. If it fails, then the phase is executed in the uppermost layer to decide what kind of failure occurred.
--   
--   'triage' does assume that the uppermost layer never fails earlier than the current layer.
--   If that assumption is false, then some 'LayerError's might be misreported as 'Error's.
triage :: (inp -> Partial err lyr) -- ^ A function executing a phase in the current layer.
       -> (inp -> Partial err upp) -- ^ A function executing the same phase in the uppermost layer.
       -> inp                      -- ^ The input.
       -> Result err lyr upp
triage lyr upp inp = case lyr inp of
    Okay res   -> Accepted res
    Fail _ err -> case upp inp of
        Okay _ -> LayerError err
        Fail pfx uppErr -> Error uppErr pfx