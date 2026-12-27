{- |
Module      : Main
Description : The @LayeredHaskell-make@ executable.
Copyright   : (c) Hangil Kim, 2026
                  Leonidas Sallos, 2026
                  Oscar Abelanet, 2026
                  Kairon Johnson, 2026
License     : MIT
Maintainer  : kimhang@oregonstate.edu
Stability   : experimental
-}
module Main (main) where

import Data.Version       (showVersion)
import System.Environment (getArgs)
import System.FilePath    ((</>))

import qualified Paths_LayeredHaskell_make as LHMake (version)

import LHMake.Data.Feature 
    (Layer,
     superimpose, superimposeUpp, 
     list, listAll, listDeps, 
     generate)
import LHMake.Text.Label  (infoLabel, hintLabel, warnLabel, errLabel)

-- | The file containing the features that @LayeredHaskell-make@ will collate and generate source files for.
features :: FilePath
features = "LayeredHaskell-make" </> "src" </> "LHMake" </> "Feature" </> "Features"

-- | The destination directory for generated source files.
src :: FilePath
src = "src"

-- | The @LayeredHaskell-make@ executable.
main :: IO ()
main = do
    args <- getArgs
    case args of
        [] -> do
            names <- getNames
            make names
        -- General information
        ["help"]    -> help
        ["version"] -> version
        -- Listing
        ["ls"]      -> list
        ["ls", "a"] -> listAll
        ["ls", "d"] -> listDeps
        ["ls", "c"] -> generate
        -- Setting and showing features
        ["show"]    -> do
            names <- getNames
            putStrLn $ infoLabel "Currently enabled: " ++ unwords names 
        "set":names
            | null names -> do
                putStrLn $ errLabel "One or more features must be enabled."
                putStrLn $ hintLabel "For information on 'set', pass 'help' as an argument to LayeredHaskell-make."
            | otherwise -> do
                writeFile features (unlines names)
                putStrLn $ infoLabel "Enabled just now: " ++ unwords names 
        -- Unrecognized input
        _  -> do
            putStrLn $ warnLabel "One or more command-line arguments were given, but they are not recognized."
            putStrLn $ warnLabel "Proceeding as if there were none..."
            names <- getNames
            make names
            putStrLn $ hintLabel "For a list of all commands, pass 'help' as an argument to LayeredHaskell-make."
    where
        getNames = do
            args <- readFile features
            return (filter (not . null) (lines args))

-- | Generates source files.
make :: Layer -> IO ()
make names = do
    superimpose names src
    superimposeUpp src

-- | Prints a succinct description for every command in @LayeredHaskell-make@.
help :: IO ()
help = do
    version
    putStrLn "help       : A list of all commands"
    putStrLn "ls <arg>   : A list of..."
    putStrLn "    ...    = none  :  ...features"
    putStrLn "    ...    = a     :  ...all features"
    putStrLn "    ...    = c     :  ...all layers (valid sets of features)"
    putStrLn "    ...    = d     :  ...all feature dependencies and implications"
    putStrLn "set <args> : Enable a set of features"
    putStrLn "     ....  = Features separated by spaces"
    putStrLn "show       : The set of currently enabled features"
    putStrLn "version    : The version"

-- | Prints the version of @LayeredHaskell-make@.
version :: IO ()
version = do
    putStrLn $ "LayeredHaskell-make version " ++ showVersion LHMake.version