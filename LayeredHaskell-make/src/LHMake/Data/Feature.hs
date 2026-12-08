{- |
Module      : LHMake.Data.Feature
Description : Language features and dependencies between them.
Copyright   : (c) Hangil Kim, 2026
                  Kairon Johnson, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental

This module provides definitions for language features and operations on them.
It also provides a number of definitions supporting the specification of dependencies between features.
-}
module LHMake.Data.Feature (
    -- * Features
    FeatureName, ModuleName, Feature (..), feature,
    -- ** Registries
    Registry, registry, resolve,
    -- ** Superimposing features
    Layer, Layer', superimpose, superimposeUpp,
    -- ** Listing features
    list, listAll, listDeps,
    -- ** Listing layers
    layers, generate, generateLayers,
    -- * Dependencies
    Dependency (..),
    -- ** Convenient synonyms
    (/\), (\/),
    -- ** Normalization
    cnf, dnf
    ) where

import Control.Monad    (forM, forM_, unless, when)
import Data.Bifunctor   (first)
import Data.Functor     (void)
import Data.List        (intercalate, sortOn)
import Data.Map         (Map)
import Data.Maybe       (maybeToList)
import Data.Set         (Set)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Exit      (die)
import System.FilePath  (pathSeparator, takeDirectory, (</>), (<.>))
import System.IO        (readFile')

import Happy.Frontend   (parseYFileContents)
import Happy.Frontend.AbsSyn
import qualified Language.Haskell.Exts as H

import qualified Data.Graph as Graph
import qualified Data.Map   as Map
import qualified Data.Set   as Set
import qualified Data.Text  as Text

import LHMake.Control.Superimposition ((-->), parseMode)
import LHMake.Data.Error              (LHsMakeError)
import LHMake.Text.Happy.Pretty       (pprHappy)
import LHMake.Text.Label              (infoLabel, hintLabel, warnLabel, errLabel)

-------------------------------------------------------------------------------
-- Features

-- | The name of a 'LH.Data.Feature.Feature'.
type FeatureName = String

-- | The name of a Haskell module or Happy grammar (which itself denotes a Haskell module).
type ModuleName = String

-- | A language feature \(f\) is represented using four primary components: a set of Haskell source files,
--   at most one Happy grammar file, and two nested sets of feature names that represent what \(f\) depends on,
--   and in what cases \(f\) is automatically enabled.
--
--   'dependsOn' and 'impliedBy' use conjunctive and disjunctive normal form respectively
--   as those choices lead to the most "natural" implementation.
--
--      ['dependsOn']: ...denotes /all/ conditions holding.
--      ['impliedBy']: ...denotes /some/ condition holding.
--
--   The two remaining components are a description of \(f\) ('descrip') and whether
--   \(f\) can be enabled manually ('hidden').
--
--   'feature' is a smart constructor for 'Feature' values that might be more preferable for use, as it uses
--   a helper datatype 'Dependency' to more idiomatically express dependencies and implications.
data Feature = Feature
    { descrip   :: String                  -- ^ A short description of \(f\).
    , modules   :: [FilePath]              -- ^ Haskell source files.
    , grammar   :: Maybe FilePath          -- ^ A Happy grammar, if any.
    , dependsOn :: Set (Set FeatureName)
        -- ^ What \(f\) depends on /in conjunctive normal form/.
        --
        --   @{{A}, {B, C}}@ means @A@ and (@B@ or @C@). See 'cnf'.
    , impliedBy :: Set (Set FeatureName)
        -- ^ What features imply \(f\) /in disjunctive normal form/.
        --
        --   @{{A}, {B, C}}@ means @A@ or (@B@ and @C@). See 'dnf'.
    , hidden    :: Bool
        -- ^ If 'True', \(f\) may only be enabled automatically.
        --   
        --   'hidden' prevents features that might produce partial or invalid files from being enabled at will.
    }

-- | Builds a 'Feature' \(f\) specified in terms of values of type 'Dependency'.
--   The two 'Dependency' arguments are automatically converted into the respective normal forms. See 'cnf' and 'dnf'.
--   
--   The filepaths 'feature' expects are relative to @LayeredHaskell-make\/src\/LH\/Feature\/@.
feature
    :: String            -- ^ A short description of \(f\). See 'descrip'.
    -> [FilePath]        -- ^ Haskell source files (specified /relatively/, e.g. @E/AbsSyn.hs@). See 'modules'.
    -> Maybe FilePath    -- ^ A Happy grammar, if any (specified /relatively/, e.g. @E/Parser.y@). See 'grammar'.
    -> Dependency        -- ^ What \(f\) depends on. See 'dependsOn'.
    -> Dependency        -- ^ What implies \(f\). See 'impliedBy'.
    -> Bool              -- ^ Whether \(f\) may only be enabled automatically. See 'hidden'.
    -> Feature
feature desc modls gram depends implied hide =
    Feature desc (map qualify modls) (fmap qualify gram) (cnf depends) (dnf implied) hide
    where qualify file = "LayeredHaskell-make" </> "src" </> "LHMake" </> "Feature" </> file

-------------------------------------------------------------------------------
-- Registries

-- | A registry maps names to their 'Feature's.
type Registry = Map FeatureName Feature

-- | The set of /all/ features.
--
--   Features that are 'hidden' are marked with an asterisk (*).
--
--   +------+-----------------------------------+------------------+------------------+
--   | Name | 'descrip'                         | 'dependsOn'      | 'impliedBy'      |
--   +======+===================================+==================+==================+
--   | @E@* | Expressions                       | /none/           | /none/           |
--   +------+-----------------------------------+------------------+------------------+
--   | @B@  | Basic types (@Int@ and @Bool@)    | @E@              | /none/           |
--   +------+-----------------------------------+------------------+------------------+
--   | @D@  | (Monomorphic) algebraic datatypes | @E@              | /none/           |
--   +------+-----------------------------------+------------------+------------------+
--   | @F@  | Functions and patterns            | @B@ or @D@       | /none/           |
--   +------+-----------------------------------+------------------+------------------+
--   | @C@* | Case expressions                  | /none/           | @F@ and @D@      |
--   +------+-----------------------------------+------------------+------------------+
--   | @L@  | List and tuple syntax             | @F@ and @D@      | /none/           |
--   +------+-----------------------------------+------------------+------------------+
--   | @P@  | (Prenex) polymorphism             | @D@              | /none/           |
--   +------+-----------------------------------+------------------+------------------+
--
--   As mentioned in the description of 'superimposeUpp', 
--   all feature-related modules are expected to begin with @LH.Feature.*@.
registry :: Registry
registry = Map.fromList
    [ ("E", feature "Expressions"
                    [ "E" </> "AbsSyn" <.> "hs"
                    , "E" </> "Pretty" <.> "hs"
                    , "E" </> "Parser" </> "Fixity" <.> "hs" ]
                    (Just ("E" </> "Parser" <.> "y"))
                    None
                    None
                    True)
    , ("B", feature "Basic types"
                    [ "B" </> "AbsSyn" <.> "hs"
                    , "B" </> "Pretty" <.> "hs"
                    , "B" </> "Parser" </> "Fixity" <.> "hs" ]
                    (Just ("B" </> "Parser" <.> "y"))
                    (Has "E")
                    None
                    False)
    , ("D", feature "Monomorphic algebraic datatypes"
                    [ "D" </> "AbsSyn" <.> "hs"
                    , "D" </> "Pretty" <.> "hs" ]
                    (Just ("D" </> "Parser" <.> "y"))
                    (Has "E")
                    None
                    False)
    , ("F", feature "Functions"
                    [ "F" </> "AbsSyn" <.> "hs"
                    , "F" </> "Pretty" <.> "hs" ]
                    (Just ("F" </> "Parser" <.> "y"))
                    (Has "B" \/ Has "D")
                    None
                    False)
    , ("C", feature "Case expressions"
                    [ "C" </> "AbsSyn" <.> "hs"
                    , "C" </> "Pretty" <.> "hs" ]
                    (Just ("C" </> "Parser" <.> "y"))
                    None
                    (Has "D" /\ Has "F")
                    True)
    , ("P", feature "Prenex polymorphism"
                    [ "P" </> "AbsSyn" <.> "hs"
                    , "P" </> "Pretty" <.> "hs" ]
                    (Just ("P" </> "Parser" <.> "y"))
                    (Has "D")
                    None
                    False)
    , ("L", feature "List and tuple syntax"
                    [ "L" </> "AbsSyn" <.> "hs"
                    , "L" </> "Pretty" <.> "hs" ]
                    (Just ("L" </> "Parser" <.> "y"))
                    (Has "D" /\ Has "F")
                    None
                    False)
    , ("X", feature "Infix operators"
                    [ "X" </> "AbsSyn" <.> "hs"
                    , "X" </> "Pretty" <.> "hs"
                    , "X" </> "Parser" </> "Fixity" <.> "hs" ]
                    (Just ("X" </> "Parser" <.> "y"))
                    None
                    (Has "B" \/ Has "F")
                    True)
    ]

-------------------------------------------------------------------------------
-- Merging features

-- | A layer is a collection of features.
type Layer = [FeatureName]

-- | An intermediate representation of layers as a 'Set'.
--   'Layer'' is used internally just for the sake of efficiency.
type Layer' = Set FeatureName

-- | Repeatedly adds to a set of feature names until nothing new gets added.
select :: Registry -> Layer' -> Layer'
select reg names
    | Set.size added == Set.size names = names
    | otherwise                        = select reg added
    where
        added = Set.unions [names, dependencies, implications]
        dependencies = foldMap (Set.unions . Set.filter ((== 1) . Set.size) . dependsOn)
                               (Map.restrictKeys reg names)
        implications = Map.keysSet (Map.filter (any (`Set.isSubsetOf` names) . impliedBy) reg)

-- | Attempts to produce the features in a valid order.
--   Specifically, every feature should occur before the features the 'dependsOn' and 'impliedBy' fields refer to.
order :: Registry -> Layer' -> LHsMakeError Layer
order reg names = fmap reverse (traverse acyclic (Graph.stronglyConnComp nodes))
    where
        nodes = [ (name, name, Set.toList (Set.unions (dependsOn feat <> impliedBy feat)))
                | (name, feat) <- Map.toList (Map.restrictKeys reg names) ]
        acyclic (Graph.AcyclicSCC name)   = Right name
        acyclic (Graph.CyclicSCC members) = Left ("These features have cyclic dependencies: " ++ unwords members)

-- | Lists every unknown feature name.
unknown :: Registry -> Layer' -> [String]
unknown reg names =
    [ "Unknown feature: " ++ name
    | name <- Set.toList (Set.filter (`Map.notMember` reg) names) ]

-- | Lists every problem with a set of feature names.
--   An empty result means that there are no problems with the set.
check :: Registry -> Layer' -> [String]
check reg names =
    unknown reg names ++
    [ "Can't automatically resolve dependencies of " ++ name ++ ", explicitly enable one of: " ++ unwords (Set.toList clause)
    | (name, feat) <- Map.toList (Map.restrictKeys reg names)
    , clause <- Set.toList (dependsOn feat)
    , Set.disjoint clause names ]

-- | With respect to a 'Registry', resolves all dependencies and implications within the input 'Layer''.
--   For instance, if the input 'Registry' is 'registry' and the input 'Layer'' is @{B}@ (taking some liberties with the notation), 
--   @'resolve' 'registry' {B, F, D} == 'Right' [B, F, D, C, E]@.
--  
--   'resolve' emits an error if any of the following are true.
--
--       * One or more 'hidden' features were manually enabled.
--       * The input 'Registry' is ill-formed in that it contains unknown features.
--       * The enabled features have dependencies that cannot be unambiguously resolved.
--
--   The last case occurs when, say, a feature @A@ depends on features @B@ or @C@, but only @A@ was manually enabled.
--   To avoid an arbitrary choice between @B@ and @C@, an error is emitted.
resolve :: Registry -> Layer' -> LHsMakeError Layer
resolve reg names = do
    let hide     = Map.keys (Map.filter hidden (Map.restrictKeys reg names))
        selected = select reg names
        errs     = check reg selected
    unless (null hide) $
        Left ("Hidden features cannot be selected directly: " ++ unwords hide)
    unless (null errs) $
        Left (intercalate "\n" errs)
    order reg selected

-- | Reads and parses the files corresponding to a language feature, 
--   producing its Haskell modules and its grammar (if any) as abstract syntax.
--
--   The result of 'load' also carries around corresponding module names, 
--   since we only want to superimpose modules of the same name.
load :: Feature -> IO (LHsMakeError (Map ModuleName (H.Module ()), Map ModuleName BookendedAbsSyn))
load feat = do
    haskellSrcs <- traverse loadFileWithPath (modules feat)
    happySrcs   <- traverse loadFileWithPath (maybeToList (grammar feat))
    return $ do
        haskell <- forM haskellSrcs (\(file, src) -> do
            modl <- parse file src
            name <- moduleName file modl
            return (name, modl))
        happy <- forM happySrcs (\(file, src) -> do
            gram <- first ((file ++ ": ") ++) (parseYFileContents src)
            header <- case gram of
                BookendedAbsSyn _ (Just header) _ _ -> Right header
                _ -> Left (file ++ ": The grammar header is empty, so I can't identify it")
            modl <- parse file header
            name <- moduleName file modl
            return (name, gram))
        return (Map.fromList haskell, Map.fromList happy)
    where
        loadFileWithPath file = do
            src <- readFile file
            return (file, src)
        parse file src = case H.parseModuleWithMode parseMode src of
            H.ParseOk modl -> Right (void modl)
            H.ParseFailed (H.SrcLoc _ l c) err ->
                Left (file ++ "@" ++ show l ++ ":" ++ show c ++ ": " ++ err)
        moduleName _ (H.Module _ (Just (H.ModuleHead _ (H.ModuleName _ name) _ _)) _ _ _) = Right name
        moduleName file _ = Left (file ++ ": The module has no header, so I can't identify it")

-- | Resolves the dependencies inherent to a 'Layer'', then superimposes modules and grammars 
--   such that a single set of Haskell modules and at most one Happy grammar is produced.
merge :: Registry -> Layer' -> IO (LHsMakeError (Map ModuleName (H.Module ()), Map ModuleName BookendedAbsSyn))
merge reg names = case resolve reg names of
    Left err      -> return (Left (errLabel err))
    Right enabled -> do
        putStrLn $ infoLabel "These features are enabled: " ++ unwords (Set.toList names)
        let automatic = filter (`Set.notMember` names) enabled
        unless (null automatic) (putStrLn
            $  infoLabel "These features were automatically enabled: "
            ++ unwords automatic)
        -- While each feature only has at most one grammar,
        -- the Map-based representation leads to a slightly simpler implementation.
        loaded <- traverse (load . (reg Map.!)) enabled
        let mergeAll maps = sequence (Map.unionsWith (\x y -> x >>= \a -> y >>= (a -->)) 
                                                     (map (fmap Right) maps))
        return $ first errLabel $ do
            (modls, grams) <- fmap unzip (sequence loaded)
            (,) <$> mergeAll modls <*> mergeAll grams

-- | Superimposes features (and implicit dependencies), and outputs files to a specified directory.
--
--   The directory should be the root of the module hierarchy (for example, @src@), 
--   since each module is written to a filepath corresponding to its name. 
--   For instance, the module @LH.Feature.AbsSyn@ with the argument @src@ produces the 
--   path @src\/LH\/Feature\/AbsSyn.hs@.
--
--   Note that 'superimpose' will write to a file /only/ if its contents have changed.
superimpose :: Layer -> FilePath -> IO ()
superimpose = superimposeWith id

-- | Invokes 'superimpose' with the most expressive (i.e., /uppermost/) layer,
--   which is a layer maximal in the sense that it ends up enabling 
--   the most features in total.
--
--   The result of 'superimposeUpp' produces modules with the prefix @LH.Feature.Upp.*@.
--   Hence, all feature-related modules are expected to begin with @LH.Feature.*@.
--
--   ====__A proof that the maximal layer exists and is unique__
--  
--   Let \(\mathcal{R}=\{f_1,\ldots,f_n\}\) be a 'Registry' of features.
--   A /layer/ \(\mathcal{L}\) is a subset of \(\mathcal{R}\), precisely, \(\mathcal{L}\subseteq\mathcal{R}\).
--   
--   We can describe membership in \(\mathcal{L}\) as a map \(\psi:\mathcal{R}\to\{0,1\}\).
--   \[\psi(f)=\begin{cases}0&\text{if }f\notin\mathcal{L}\\1&\text{if }f\in\mathcal{L}\end{cases}\]
--   For each feature \(f\), we have two /positive/ Boolean formulas \(D_f\) and \(I_f\) representing 'dependsOn' and 'impliedBy', respectively.
--   (By positive, we mean Boolean formulas that involve only variables, constants, conjunction, and disjunction.)
--   Each feature then is accompanied by two constraints.
--   \[\psi(f)\implies{D_f}\qquad\qquad{I_f}\implies\psi(f)\]
--   A layer is termed /valid/ if all dependency and implication constraints are satisfied. (Note that 'resolve'\'s role is to always produce a valid layer.)
--
--   Consider the layer \(\mathcal{L}_\text{max}=\mathcal{R}\), which is the layer enabling every feature in \(\mathcal{R}\).
--   Since \(D_f\) and \(I_f\) are always positive Boolean formulas, every constraint in \(\mathcal{L}_\text{max}\) is satisfied when every feature is enabled, which is indeed the case.
--   Therefore, \(\mathcal{R}\) (by definition of \(\mathcal{L}_\text{max}\)) is itself a valid layer.
--   Furthermore, since every possible layer \(\mathcal{L}\) satisfies \(\mathcal{L}\subseteq\mathcal{R}\), it follows that
--   \(\mathcal{R}\) contains every valid layer and is therefore the unique maximal valid layer. \(\square\)
--
--   What this means for the implementation is that 'registry' is itself the uppermost layer. Very cool!
superimposeUpp :: FilePath -> IO ()
superimposeUpp dir = do
    allLayers <- generateLayers
    -- The registry is the uppermost layer, which follows from the proof above!
    -- The additional computation here is just to elide any implications...
    --
    -- The following definition of maximal would also suffice if we wanted to accept the potentially longer output.
    -- let maximal = Map.keys (Map.filter (not . hidden) registry)
    let total   = Set.size . select registry . Set.fromList
        maximal = case sortOn (negate . total) allLayers of
            (most:_) -> most
            [] -> []
    putStrLn $ hintLabel $ "LayeredHaskell-make identified the maximal layer: " 
                        ++ if null maximal then "[]" else unwords maximal
    when (null maximal) (putStrLn $ warnLabel "The maximal layer contains no features.")
    superimposeWith upp maximal dir
    where 
        -- Replaces all instances of `LH.Feature.' with `LH.Feature.Upp.'
        -- while also keeping existing instances of `LH.Feature.Upp.' the same.
        upp = Text.unpack 
            . replaceWith "LH.Feature." "LH.Feature.Upp." 
            . replaceWith "LH.Feature.Upp." "LH.Feature." 
            . Text.pack
        -- Replaces all instances of a with b.
        replaceWith a b = Text.replace (Text.pack a) (Text.pack b)

-- | A helper for 'superimpose' and 'superimposeUpp'.
superimposeWith :: (String -> String) -- ^ A renaming function for module names.
                -> Layer
                -> FilePath 
                -> IO ()
superimposeWith rename names dir = do
    putStrLn $ infoLabel "LayeredHaskell-make is starting up..."
    (haskell, happy) <- merge registry (Set.fromList names) >>= either die return
    forM_ (Map.toList haskell) $ \(name, modl) ->
        writeIfChanged
            (dir </> toPath (rename name) <.> "hs")
            (rename (H.prettyPrint modl))
    forM_ (Map.toList happy) $ \(name, gram) ->
        writeIfChanged
            (dir </> toPath (rename name) <.> "y")
            (rename (pprHappy gram))
    putStrLn $ infoLabel "Done!"
    where
        toPath = map (\ch -> if ch == '.' then pathSeparator else ch)

-- | Writes to a file only if its content differs.
--   This way, we don't need to recompile everything on every build.
writeIfChanged :: FilePath -> String -> IO ()
writeIfChanged path new = length new `seq` do
    createDirectoryIfMissing True (takeDirectory path)
    exists <- doesFileExist path
    same   <- if exists then fmap (== new) (readFile' path) else return False
    unless same $ do
        writeFile path new
        putStrLn $ infoLabel "Updated source file " ++ path

-------------------------------------------------------------------------------
-- Listing features

-- | Colors a string representing features that can be enabled manually.
colored :: String -> String
colored s = "\ESC[35m" ++ s ++ "\ESC[0m"

-- | Prints a heading, then on each line, a feature's name and an additional detail, if applicable.
--   Names that can be enabled manually (that is, those that aren't 'hidden') are 'colored'
--   alongside a note explaining the coloring whenever the registry has any hidden features.
printFeatures :: String -> Registry -> (Feature -> String) -> IO ()
printFeatures heading reg det = do
    putStrLn $ infoLabel heading
    when (any hidden reg) $
        putStrLn $ infoLabel ("Note that only " ++ colored "colored" ++ " features can be enabled manually.")
    forM_ (Map.toList reg) $ \(name, feat) ->
        putStrLn $ infoLabel ((if hidden feat then name else colored name) ++ ": " ++ det feat)

-- | Lists all non-'hidden' features in the 'registry' including their descriptions. See 'descrip'.
list :: IO ()
list = printFeatures "Listing features..." (Map.filter (not . hidden) registry) descrip

-- | Lists all features, including 'hidden' ones, in the 'registry' including their descriptions. See 'descrip'.
listAll :: IO ()
listAll = printFeatures "Listing all features..." registry descrip

-- | Lists all dependencies and implications between features in the 'registry'.
listDeps :: IO ()
listDeps = printFeatures "Listing all dependencies and joint implications..." registry detail
    where
        detail feat
            | null parts = "none"
            | otherwise  = intercalate ", " parts
            where parts = describe "depends on "  " or "  " and " (dependsOn feat)
                       ++ describe "implied by " " and "  " or "  (impliedBy feat)
        -- Pretty-prints a nested set of names, or nothing if it is empty.
        describe prefix inner outer xss =
            [ prefix ++ intercalate outer
                [ if Set.size xs > 1 && Set.size xss > 1 then "(" ++ s ++ ")" else s
                | xs <- Set.toList xss, let s = intercalate inner (Set.toList xs) ]
            | not (Set.null xss) ]

-------------------------------------------------------------------------------
-- Listing layers

-- | Generates a list of all layers generatable from the features in the 'registry'.
--
--   The Boolean paired with a 'FeatureName' is 'True' when the feature must be enabled manually.
layers :: LHsMakeError [[(FeatureName, Bool)]]
layers = do
    mapM_ Left (unknown registry (foldMap (Set.unions . dependsOn) registry))
    fmap (filter (not . null)) $
        forM (filter (null . check registry)
                     (Set.toList
                         (Set.map (select registry)
                                  (Set.powerSet (Map.keysSet (Map.filter (not . hidden) registry))))))
             (\names -> fmap (map (\name -> (name, manual names name)))
                             (order registry names))
    where
        -- A feature for which manual returns True must be selected manually.
        -- False means that the feature can be automatically enabled as a dependency.
        manual names name = not (name `Set.member` select registry (Set.delete name names))

-- | Generates and prints a list of all possible (non-redundant) layers from the features in the 'registry', 
--   with dependencies and implications automatically resolved.
--   Features that must be manually enabled are printed in color.
generate :: IO ()
generate = do
    putStrLn $ infoLabel "Listing all (non-redundant) layers..."
    putStrLn $ infoLabel ("Note that only " ++ colored "colored" ++ " features need to be enabled manually. ")
            ++ "The rest can be automatically resolved."
    either (putStrLn . errLabel) report layers
    where
        report entries = do
            mapM_ (putStrLn . infoLabel . unwords . map paint) entries
            putStrLn $ infoLabel (show (length entries)) ++ " layers found!"
        paint (name, manual) = if manual then colored name else name

-- | Extracts the layers colored by 'generate'.
generateLayers :: IO [Layer]
generateLayers =
    either (die . errLabel)
           (return . filter (not . null) . map (map fst . filter snd))
           layers

-------------------------------------------------------------------------------
-- Dependencies

-- | A dependency is expressed as a positive Boolean formula of feature names.
data Dependency
    = None                -- ^ A dependency that can always be satisfied.
    | Has FeatureName     -- ^ A dependency on a single feature.
    | All [Dependency]    -- ^ All specified dependencies must be satisfied.
    | Any [Dependency]    -- ^ At least one specified dependency must be satisfied.
    deriving (Eq, Show)

-------------------------------------------------------------------------------
-- Composing and normalizing dependencies

-- | A convenient synonym for describing a /conjunction/ of dependencies, 
--   that is, @A '/\' B@ means @A@ /and/ @B@ must be enabled.
(/\) :: Dependency -> Dependency -> Dependency
a /\ b = All [a, b]

infixr 3 /\

-- | A convenient synonym for describing a /disjunction/ of dependencies, 
--   that is, @A '\/' B@ means @A@ /or/ @B@ must be enabled.
(\/) :: Dependency -> Dependency -> Dependency
a \/ b = Any [a, b]

infixr 2 \/

-- | Takes the cartesian product of two nested sets and unions each pair.
combine :: Ord a => Set (Set a) -> Set (Set a) -> Set (Set a)
combine xs ys = Set.map (uncurry Set.union) (Set.cartesianProduct xs ys)

-- | Computes the conjunctive normal form (CNF) of a 'Dependency'.
--   See 'dependsOn'.
--
--   CNF denotes a set of requirements, each a set of features that must /all/ be enabled.
cnf :: Dependency -> Set (Set FeatureName)
cnf None       = Set.empty
cnf (Has name) = Set.singleton (Set.singleton name)
cnf (Any deps) = foldr (combine . cnf) (Set.singleton Set.empty) deps
cnf (All deps) = foldMap cnf deps

-- | Computes the disjunctive normal form (DNF) of a 'Dependency'.
--   See 'impliedBy'.
--
--   DNF denotes a set of alternatives, each a set of features that of which /one/ must be enabled.
dnf :: Dependency -> Set (Set FeatureName)
dnf None       = Set.empty
dnf (Has name) = Set.singleton (Set.singleton name)
dnf (Any deps) = foldMap dnf deps
dnf (All deps) = foldr (combine . dnf) (Set.singleton Set.empty) deps
