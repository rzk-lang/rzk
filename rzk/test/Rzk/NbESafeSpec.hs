{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
module Rzk.NbESafeSpec (spec) where

import qualified Data.Text as T
import qualified Language.Rzk.Syntax as Syntax
import qualified Rzk.Check as N
import Test.Hspec

run :: [T.Text] -> ([String], [String])
run ds = case Syntax.parseModule (T.unlines ("#lang rzk-1" : ds)) of
  Left err -> error (T.unpack err)
  Right m -> case N.checkModules N.defaultOptions { N.optVerbosity = N.Silent } [("safe.rzk", m)] of
    N.Checked _ _ errors warnings _ _ -> (map N.errorTag errors, map N.warningTag warnings)

strict :: T.Text
strict = "#set-option \"rstt-safe\" = \"error\""

-- Extend the mixed family of Rzk.SchematicSpec with eliminations between
-- the split and the type argument.
spec :: Spec
spec = describe "NbE fragment judgements" $ do
  let index = "(i : 2 | i === 0_2 ∨ i === 1_2)"
      receive = "#postulate receive (A : U) : Unit"
      ident = "#def id (A : U) (x : A) : A := x"
      choose ty l r = "#def choose " <> index <> " : " <> ty <>
        " := recOR (i === 0_2 ↦ " <> l <> ", i === 1_2 ↦ " <> r <> ")"
      functions r = choose "Unit → U" "(\\ (x : Unit) → Unit)" ("(\\ (x : Unit) → " <> r <> ")")
      accepted = ([], [])
      rejected = (["TypeErrorRSTT"], ["RSTTSchematicWarning"])
  it "distinguishes the two endpoints even after a successful instance" $ do
    let ds = [strict, ident, functions "U", "#def good : Unit := id (choose 0_2 unit) unit"]
    run ds `shouldBe` accepted
    run (ds <> ["#def bad : U := id (choose 1_2 unit) Unit"]) `shouldBe` rejected

  mapM_ (\(result, verdict) -> describe (T.unpack result) $ do
    let argument family arg = run [strict, receive, family,
          "#def test " <> index <> " : Unit := receive (" <> arg <> ")"]
    it "checks both branches under application" $
      argument (functions result) "choose i unit" `shouldBe` verdict
    it "opens a family at a fresh admissible index" $
      run [strict, receive, functions result,
           "#def take (F : " <> index <> " → Unit → U) : Unit := receive (F 0_2 unit)",
           "#def test : Unit := take choose"] `shouldBe` verdict
    it "retains both applications" $ do
      let f r = "(\\ (x : Unit) (y : Unit) → " <> r <> ")"
      argument (choose "Unit → Unit → U" (f "Unit") (f result)) "choose i unit unit"
        `shouldBe` verdict
    it "checks the first projection" $
      argument (choose "Σ (X : U), Unit" "(Unit, unit)" ("(" <> result <> ", unit)"))
        "first (choose i)" `shouldBe` verdict
    it "checks the second projection" $
      argument (choose "Σ (x : Unit), U" "(unit, Unit)" ("(unit, " <> result <> ")"))
        "second (choose i)" `shouldBe` verdict
    ) [("U", rejected), ("(Unit → Unit)", accepted)]
