module Main (main) where

import Test.Hspec

import qualified LH.Test.Text.Lexer as Lexer
import qualified LH.Test.All        as All

main :: IO ()
main = hspec $ do
    describe "lexer" Lexer.spec
    All.spec