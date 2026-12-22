{-# LANGUAGE OverloadedStrings #-}

-- | The surface parser: the deprecated forms removed from the grammar must be
-- rejected, and their modern replacements must still parse.
--
-- The removed forms are the ones deprecated since v0.5.0: braces around
-- parameters (with or without a tope), angle brackets around extension types,
-- and the 4-argument @recOR@.
module Rzk.ParserSpec (spec) where

import           Data.Either         (isLeft, isRight)
import qualified Data.Text           as T
import           Test.Hspec

import qualified Language.Rzk.Syntax as Rzk

rejects :: T.Text -> Expectation
rejects t = Rzk.parseTerm t `shouldSatisfy` isLeft

parses :: T.Text -> Expectation
parses t = Rzk.parseTerm t `shouldSatisfy` isRight

spec :: Spec
spec = do
  describe "source ranges" $ do
    it "includes parentheses in the application and preserves the inner ranges" $
      case Rzk.parseTerm "(f t) ≥ (g s)" of
        Right term@(Rzk.App _ (Rzk.App _ lhs op) rhs) ->
          map Rzk.hasPosition [term, lhs, op, rhs] `shouldBe`
            [ Just ((1, 1), (1, 14)), Just ((1, 2), (1, 5))
            , Just ((1, 7), (1, 8)), Just ((1, 10), (1, 13)) ]
        other -> expectationFailure (show other)

    it "ends before a comment and the layout separator" $ do
      let src = "#lang rzk-1\n#define f (t s : 2) : TOPE := t ≥ s -- comment\n#check unit : Unit\n"
      case Rzk.parseModule src of
        Right (Rzk.Module _ _ [cmd@(Rzk.CommandDefine _ _ _ _ _ body), _]) -> do
          Rzk.hasPosition cmd `shouldBe` Just ((2, 1), (2, 36))
          Rzk.hasPosition body `shouldBe` Just ((2, 31), (2, 36))
        other -> expectationFailure (show other)

  describe "removed deprecated forms are parse errors" $ do
    it "4-argument recOR" $
      rejects "recOR(psi, phi, a, b)"
    it "angle brackets around an extension type" $
      rejects "<(t : 2 | TOP) → A>"
    it "angle brackets around an extension type (ASCII)" $
      rejects "<(t : 2 | TOP) -> A>"
    it "braces around a typed parameter" $
      rejects "{x : A} -> B"
    it "braces around a shape parameter" $
      rejects "{t : 2 | TOP} -> A"
    it "braces around a parenthesised shape parameter" $
      rejects "{(t : 2) | TOP} -> A"
    it "braces around a shape parameter of a lambda" $
      rejects "\\ {t : 2 | TOP} -> t"

  describe "the modern replacements still parse" $ do
    it "recOR over restrictions" $
      parses "recOR(psi |-> a, phi |-> b)"
    it "extension type as a shaped function type" $
      parses "(t : 2 | TOP) -> A"
    it "typed parameter in parentheses" $
      parses "(x : A) -> B"
    it "shape parameter of a lambda" $
      parses "\\ (t : 2 | TOP) -> t"
