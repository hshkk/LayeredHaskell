{- |
Module      : LH.Text.Parser.Error
Description : Lexical and syntax errors.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides a representation of lexical and syntax errors, including those that are layer-specific.
A number of definitions for identifying sources of layer-specific syntax errors is thus included in this module.
-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
module LH.Text.Parser.Error (
    -- * Errors
    LHsTextError (..), 
    -- ** Pointing to previous places in the source
    prevLabel,
    -- ** Lists of expected tokens
    Exp, ExpList,
    -- ** Sources of layer-specific errors
    -- | To identify sources of layer-specific syntax errors, note that the parser and AST corresponding to the /uppermost/ layer is used.
    --   This follows from the notion that these errors occur when a layer's parser fails while the uppermost layer's parser succeeds.
    laterError,
    layerReason, declReason, exprReason, typeReason,
    ) where

import Control.Applicative ((<|>))
import Data.Char           (isAscii)
import Data.Foldable       (asum)
import Data.Maybe          (isJust, fromMaybe)
import Data.Sequence       (Seq(..))
import Data.Text           (Text)

import Errata

import qualified Data.Sequence as Seq
import qualified Data.Text     as Text

import LH.Control.Partial 
    (Partial (..), prefixOf, Layered (..))
import LH.Data.Error
import LH.Data.SrcLoc 
    (LHsPos (..), LHsSpan (..), L(..))
import LH.Text.Parser.Brackets (LHsBracket(LHsBracket), pprOpenBracketType)
import LH.Text.Pretty
    ((<+>), quotes)
import LH.Text.Token  
    (LHsToken (..), pprToken, isVirtual, isKeyword, isOperator)

import qualified LH.Feature.Upp.AbsSyn as Upp

-- | A single phrase standing in for a expected token.
type Exp = Text

-- | A list of phrases standing in for a list of expected tokens.
type ExpList = [Text]

-------------------------------------------------------------------------------
-- Text-related errors

-- | A text-related error emitted by the lexer or parser.
data LHsTextError
    = LexicalError    !LHsPos !Text         -- ^ A lexical error emitted by Alex.
    | UnclosedComment !LHsPos               -- ^ An unclosed multi-line comment error emitted by Alex.
    | ParseError      !LHsSpan !LHsToken !(Maybe (LHsSpan, Label)) !ExpList
        -- ^ A parse error emitted by Happy. 
        --
        --   The first argument indicates where an unexpected token (the second argument) starts and ends in the source.
        --   The (optional) third argument is a previous place in the source alongside a label (see 'prevLabel').
        --   The fourth argument is a list of phrases indicating what was expected to come next (see 'LH.Text.Parser.ExpList.toPhrases').
    | PossibleEq      !LHsSpan !ExpList
        -- ^ A parse error related to a possible incorrect usage of @\'=\'@ emitted by Happy.
        --
        --   'PossibleEq' is emitted in cases where it can be inferred that @\'=\'@ was probably used mistakenly. (That is, in place of @\'==\'@.)
        --   This occurs when the erroneous token was 'LHsTkEq' and @\'==\'@ was an expected token. Note that this heuristic does miss some cases where
        --   'PossibleEq' might apply due to the way Happy decides which tokens were expected. One such case is @x = y = 2@.
    deriving (Eq, Show)

-- | The error code prefix for text-related errors is @T@.
errorCodePrefix :: Text
errorCodePrefix = "T"

-- | +-------------------------------------------------------------+
--   | Text-related error codes                                    |
--   +=============================================================+
--   | __Lexical errors (@T00@-@T09@)__                            |
--   +-------------------------------+-----------------------------+
--   | @T00@                         | Generic lexical error       |
--   +-------------------------------+-----------------------------+
--   | @T01@                         | Unclosed comment            |
--   +-------------------------------+-----------------------------+
--   | __Parse errors (@T10@-@T19@)__                              |
--   +-------------------------------+-----------------------------+
--   | @T10@                         | Generic syntax error        |
--   +-------------------------------+-----------------------------+
--   | @T11@                         | Indentation error           |
--   +-------------------------------+-----------------------------+
--   | @T12@                         | Possible incorrect @\'=\'@  |
--   +-------------------------------+-----------------------------+
--   | __Layer-specific errors (@T90@-@T99@)__                     |
--   +-------------------------------+-----------------------------+
--   | @T99@                         | Layer-specific syntax error |
--   +-------------------------------+-----------------------------+
instance LHsHasErrorCode (Layered LHsTextError a) where
    errorCodeWith (Error (LexicalError _ _))  
        = errorCode errorCodePrefix "00"
    errorCodeWith (Error (UnclosedComment _)) 
        = errorCode errorCodePrefix "01"
    errorCodeWith (Error (ParseError _ bad _ _))
        | isVirtual  bad = errorCode errorCodePrefix "11"
        | otherwise      = errorCode errorCodePrefix "10"
    errorCodeWith (Error (PossibleEq _ _))   
        = errorCode errorCodePrefix "12"
    errorCodeWith (LayerError _ _)   
        = errorCode errorCodePrefix "99"

-- | Finds a previous place in the source worth pointing at.
--
--       [Brackets]:       If there is an unclosed bracket, 'prevLabel' will point to the bracket that opened it.
--       [Virtual tokens]: If the unexpected token is virtual and 'LH.Text.Parser.Monad.stNVirt' is not 'Nothing', 
--                         then 'prevLabel' points to 'LH.Text.Parser.Monad.stNVirt' and states @"this definition is incomplete from here"@.
prevLabel :: LHsToken                 -- ^ An unexpected token.
          -> [LHsBracket]             -- ^ A stack of unclosed brackets. 
                                      --   See 'LH.Text.Parser.Monad.stBrack'.
          -> Maybe LHsSpan            -- ^ The span of the last seen non-virtual token. 
                                      --   See 'LH.Text.Parser.Monad.stNVirt'.
          -> Maybe (LHsSpan, Label)
prevLabel tok brs nv
    | not (isVirtual tok)          = Nothing
    -- If a bracket is unclosed...
    | LHsBracket bty sp : _ <- brs = 
        Just (sp, "this" <+> quotes (pprOpenBracketType bty) <+> "is never closed")
    -- If a definition is incomplete...
    | isVirtual tok, Just sp <- nv = Just (sp, "this definition is incomplete from here")
    | otherwise                    = Nothing

-- | The wording for lexical and syntax errors are mostly defined within this instance.
instance LHsError LHsTextError where
    buildError file err@(LexicalError pos bad) =
        errataSimple
            (Just $ errorCodeWith (Error err) <+> "Unexpected" <+> quotes bad)
            (underline file (spanFrom pos (Text.length bad)) "not sure how to interpret this symbol")
            lexicalHint
            where
                lexicalHint
                    | Text.any (not . isAscii) bad =
                        Just $ possibleFix "use only ASCII characters in program text\n"
                            <> reason "outside of comments, Layered Haskell does not support Unicode symbols"
                    | bad == "!=" = 
                        Just $ possibleFix ("maybe you meant" <+> quotes "/=" <> "?\n")
                            <> reason ("Layered Haskell uses" <+> quotes "/=" <+> "for inequality, not" <+> quotes "!=")
                    | bad == "\\=" = 
                        Just $ possibleFix ("maybe you meant" <+> quotes "/=" <> "?\n")
                            <> reason ("Layered Haskell uses" <+> quotes "/=" <+> "for inequality, not" <+> quotes "\\=")
                    | bad == "=>" = 
                        Just $ possibleFix ("maybe you meant" <+> quotes "->" <> "?")
                    | bad == "{" = 
                        Just $ reason "Layered Haskell doesn't use braces"
                    | bad == "}" = 
                        Just $ reason "Layered Haskell doesn't use braces"
                    | bad == ";" = 
                        Just $ reason "Layered Haskell doesn't use semicolons"
                    | bad == "\"" = 
                        Just $ possibleFix "remove all double quotes\n"
                            <> reason "Layered Haskell does not support string literals"
                    | bad == "\'" = 
                        Just $ possibleFix "use single quotes only as part of a variable or constructor name\n"
                            <> reason "Layered Haskell does not support character literals"
                    | bad == "&" = 
                        Just $ possibleFix ("maybe you meant" <+> quotes "&&" <> "?\n")
                            <> reason ("Layered Haskell uses" <+> quotes "&&" <+> "for logical AND, not" <+> quotes "&")
                    | otherwise = Nothing
    buildError file err@(UnclosedComment pos) =
        errataSimple
            (Just $ errorCodeWith (Error err) <+> "Unclosed comment")
            (underline file (spanFrom pos 2) "this comment is never closed")
            commentHint
        where
            commentHint = Just $ possibleFix $
                "add" <+> quotes "-}" <+> "somewhere after" <+> quotes "{-" <+> "to close the comment"
    buildError file err@(ParseError (LHsSpan start end) bad prev exs) =
        errataSimple
            (Just $ errorCodeWith (Error err) <+> "Syntax error")
            (underlines file main label prev)
            body
        where
            -- Virtual tokens have an empty span, so we underline at least one character.
            main  = LHsSpan start (end { posCol = max (posCol end) (posCol start + 1) })
            exl   = "expected" <+> Text.intercalate " or " exs
            -- A label for the underlined token.
            -- A virtual token uses the `parseErrorLabel' since the expected list can't say why the error occurred in general.
            -- A non-virtual token uses the expected list, since the `parseErrorLabel' message would just repeat what it intends to say.
            -- If the expected list is empty, then we can just use `parseErrorLabel' message, because it's better than nothing!
            label | isVirtual bad || null exs = parseErrorLabel bad
                  | otherwise                 = exl
            -- The body for the error here is just the expected list if the label wasn't able to show it.
            body  | isVirtual bad && not (null exs) = Just exl
                  | otherwise                       = Nothing
    buildError file err@(PossibleEq sp exs) =
        errataSimple
            (Just $ errorCodeWith (Error err) <+> "Syntax error")
            (underline file sp exl)
            possibleEqHint
        where
            exl = "expected" <+> Text.intercalate " or " exs
            possibleEqHint = 
                Just $ possibleFix ("maybe you meant" <+> quotes "==" <> "?\n")
                    <> reason ("Layered Haskell uses" <+> quotes "==" <+> "for equality, not" <+> quotes "=")

-- | Labels for unexpected tokens in 'ParseError's.
parseErrorLabel :: LHsToken -> Label
parseErrorLabel LHsTkVSemi  = "a new definition starts here, but the previous one is incomplete"
parseErrorLabel LHsTkVClose = "something before this is incomplete"
parseErrorLabel _           = "this was not expected here"

-- | The wording for /layer-specific/ syntax errors are mostly defined within this instance.
instance LHsError (Layered LHsTextError Upp.LHsProg) where
    buildError file (Error err) = buildError file err
    buildError file lyrErr@(LayerError err upp) = case upp of
        Fail _ laterErr | Seq.null uppAst && not suff -> buildError file laterErr
        _ -> case err of
            ParseError sp _ _ _ ->
                errataSimple
                    (Just $ errorCodeWith lyrErr <+> "Layer-specific syntax error")
                    (underline file sp (fromMaybe "this was not expected here" label))
                    fix
            _ -> buildError file err
        where
            uppAst = fromMaybe Seq.empty (prefixOf upp)
            (label, fix) = layerReason err uppAst
            suff = isJust (fst (layerReason err Seq.empty))

-------------------------------------------------------------------------------
-- Sources of layer-specific errors

-- | Produces the uppermost parser's error if it occurs /after/ the enabled layer's error.
--   This is called when the uppermost parser got past the token the enabled layer rejected,
--   but it errored for some different reason at a later point.
laterError :: LHsTextError    -- ^ The lower layer's error.
           -> LHsTextError    -- ^ The uppermost layer's error.
           -> Maybe LHsTextError
laterError (ParseError (LHsSpan s _) _ _ _) (ParseError usp@(LHsSpan u _) tok prev _)
    | u > s = Just (ParseError usp tok prev [])
laterError _ _ = Nothing

-- | Attempts to identify the source of a 'LayerError' (and thus a 'ParseError'), producing a label and a possible fix.
--
--   Some tokens alone are sufficient to identify the issue, like keywords or operators.
--   Others, like variables, aren't enough to figure out what went wrong, so 'layerReason' will search the AST produced by the
--   uppermost parser to identify the discrepancy.
layerReason :: LHsTextError -> Seq (L Upp.LHsDecl) -> (Maybe Label, Maybe PossibleFix)
layerReason (ParseError (LHsSpan start _) bad _ _) decls
    -- If the token alone is sufficient to identify the issue...
    | Just why <- explain =
        ( Just ("the use of" <+> qbad <+> "is not enabled")
        , Just (possibleFix (rmv <> "\n") <> reason (qbad <+> why)) )
    | isKeyword  bad   = (Just ("keyword"  <+> qbad <+> "is not enabled"), Just (possibleFix rmv))
    | isOperator bad
    , Nothing <- label = (Just ("operator" <+> qbad <+> "is not enabled"), Just (possibleFix rmv))
    -- Otherwise, we search the rest of the AST to figure out what went wrong.
    | otherwise        = (label, possibleFix "remove that or switch to a layer enabling it" <$ label)
        -- Note that (<$) is just a shortcut for the following.
        -- case label of
        --     Just _  -> Just (possibleFix ...)
        --     Nothing -> Nothing
    where
        label = asum (fmap (declReason start) decls)
        qbad = quotes (pprToken bad)
        rmv  = "remove all instances of" <+> qbad <+> "or switch to a layer enabling it"
        -- Explains tokens whose purpose might not be obvious to students.
        explain = case bad of
            LHsTkLam   -> Just "begins a lambda (i.e., an anonymous function), but it isn't enabled in every layer"
            LHsTkArrow -> Just "is used in function definitions, but it isn't enabled in every layer"
            LHsTkPipe  -> Just "separates definitions in a data declaration, but it isn't enabled in every layer"
            _          -> Nothing
layerReason _ _ = (Nothing, Nothing)

-- | Searches a declaration for the source of a 'LayerError' beginning at the given position.
declReason :: LHsPos -> L Upp.LHsDecl -> Maybe Label
declReason pos (L _ d) = case d of
    Upp.LHsEqn  _ ps  e  -> firstAt pos ps "patterns are not enabled" <|> exprReason pos e
    Upp.LHsSig  _ t      -> typeReason pos t
    Upp.LHsType _ tvs t  -> firstAt pos tvs "type parameters are not enabled" <|> typeReason pos t
    -- We don't have a feature for constructor fields, so we only need to search through the types.
    Upp.LHsData _ tvs cs ->
            firstAt pos tvs "type parameters are not enabled" 
        <|> asum (fmap (\(_, fs) -> asum (fmap (typeReason pos) fs)) cs)

-- | Searches an expression for the source of a 'LayerError' beginning at the given position.
exprReason :: LHsPos -> L Upp.LHsExpr -> Maybe Label
exprReason pos (L (LHsSpan s n) e) = case e of
    Upp.LHsInt _ | s == pos -> Just "integer literals are not enabled"
    Upp.LHsList xs
        | s == pos  -> Just "lists are not enabled"
        | otherwise -> asum (fmap (exprReason pos) xs)
    Upp.LHsTuple xs  -> between pos xs "tuples are not enabled" <|> asum (fmap (exprReason pos) xs)
    Upp.LHsLet ds b  -> asum (fmap (declReason pos) ds) <|> exprReason pos b
    Upp.LHsApp f x   -> exprReason pos f <|> exprReason pos x
    Upp.LHsPre _ | s <= pos && pos <= n -> 
        -- TODO: This isn't optimal, but I don't think it's possible to differentiate
        --       between disabled prefix operators and a disabled binary operator in this context.
        --       The issue is that the position pointed to is the binary operator itself (via the Bin nonterminal),
        --       and not the beginning of '(' Bin ')'.
        Just "prefix operators are not enabled, or this operator is not enabled"
    Upp.LHsBin _ l r -> exprReason pos l <|> exprReason pos r
    Upp.LHsNeg x     -> exprReason pos x
    Upp.LHsIf c t f  -> exprReason pos c <|> exprReason pos t <|> exprReason pos f
    Upp.LHsLam _ b   -> exprReason pos b
    Upp.LHsCase f as -> exprReason pos f <|> asum (fmap (exprReason pos . snd) as)
    _            -> Nothing

-- | Searches a type for the source of a 'LayerError' beginning at the given position.
typeReason :: LHsPos -> L Upp.LHsType -> Maybe Label
typeReason pos (L (LHsSpan s _) t) = case t of
    Upp.LHsTyVar _
        | s == pos    -> Just "type variables are not enabled"
    Upp.LHsTyList x
        | s == pos    -> Just "list types are not enabled"
        | otherwise   -> typeReason pos x
    Upp.LHsTyTuple xs -> 
        between pos xs "tuple types are not enabled" <|> asum (fmap (typeReason pos) xs)
    Upp.LHsTyFn a b   -> typeReason pos a <|> typeReason pos b
    Upp.LHsTyCon _ as ->
        let firstAtTyCon =
                firstAtWith $ \x -> case x of
                    Upp.LHsTyVar _ -> "type variables are not enabled"
                    _              -> "type arguments are not enabled"
        in firstAtTyCon pos as <|> asum (fmap (typeReason pos) as)
    _ -> Nothing

-- | Produces a label if the first item in a 'Seq'uence begins at the given position.
firstAt :: LHsPos -> Seq (L a) -> Label -> Maybe Label
firstAt pos xs msg = firstAtWith (const msg) pos xs

-- | Selects a label if the first item in a 'Seq'uence begins at the given position.
firstAtWith
    :: (a -> Label) -- ^ A function selecting a label based on the first item's value.
    -> LHsPos       -- ^ The position at which the first item must begin.
    -> Seq (L a)    -- ^ A sequence whose first item is inspected.
    -> Maybe Label
firstAtWith labelAt pos (L (LHsSpan s _) arg :<| _)
    | s == pos  = Just (labelAt arg)
firstAtWith _ _ _ = Nothing

-- | Produces a label if the given position lies between the first and second items in a 'Seq'uence.
--
--   'between' is used to search for the comma in a tuple.
between :: LHsPos -> Seq (L a) -> Label -> Maybe Label
between pos (L (LHsSpan _ e) _ :<| L (LHsSpan s _) _ :<| _) msg
    | e <= pos && pos < s = Just msg
between _ _ _ = Nothing