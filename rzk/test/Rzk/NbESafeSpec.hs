{-# LANGUAGE CPP #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
module Rzk.NbESafeSpec (spec) where

import qualified Data.Text as T
import qualified Language.Rzk.Syntax as Syntax
import qualified Rzk.Check as N
import qualified Rzk.Check.Monad as M
import qualified Rzk.Check.Safe as Safe
import qualified Rzk.Check.Value as Value
import Test.Hspec
#ifdef LSP_ENABLED
import qualified Language.Rzk.VSCode.Checker as Editor
import qualified Language.Rzk.VSCode.Env as Env
import Rzk.Diagnostic (diagnosticCode)
#endif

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
    let pairVerdict = if result == "U"
          then (replicate 2 "TypeErrorRSTT", replicate 2 "RSTTSchematicWarning")
          else accepted
    -- Reject both the invalid pair and the use of its failed definition.
    it "checks the first projection" $
      argument (choose "Σ (X : U), Unit" "(Unit, unit)" ("(" <> result <> ", unit)"))
        "first (choose i)" `shouldBe` pairVerdict
    it "checks the second projection" $
      argument (choose "Σ (x : Unit), U" "(unit, Unit)" ("(unit, " <> result <> ")"))
        "second (choose i)" `shouldBe` pairVerdict
    ) [("U", rejected), ("(Unit → Unit)", accepted)]

  it "checks erased annotations and dependencies in their defining scope" $ do
    let defs = [ident, "#def bad : U := id U Unit", strict]
    run (defs <> ["#def good : Unit := unit"]) `shouldBe` accepted
    run (defs <> ["#def test : Unit := let x : bad := unit in unit"]) `shouldBe` rejected
    run (defs <> ["#def test : unit = unit := refl_{unit : bad}"]) `shouldBe` rejected
    run [strict, ident, "#def test : Unit := let x : id U Unit := unit in unit"]
      `shouldBe` rejected
  it "does not reuse a failed warning-mode check" $ do
    run ["#set-option \"rstt-safe\" = \"warn\"", ident,
         "#def bad : U := id U Unit", strict, "#def test : U := bad"]
      `shouldBe` (["TypeErrorRSTT"], replicate 2 "RSTTSchematicWarning")

  it "checks projected families directly, independently of pair formation" $ do
    let probe body projection expected = do
          let src = T.unlines ["#lang rzk-1", body,
                "#def test " <> index <> " : U := " <> projection <> " (choose i)"]
          case Syntax.parseModule src of
            Left err -> expectationFailure (T.unpack err)
            Right m -> case N.checkModules N.defaultOptions { N.optVerbosity = N.Silent } [("pairs", m)] of
              N.Checked cs@(N.ContextWithScope _ ctx) _ [] _ _ _
                | Just x <- N.lookupNamed "test" ctx
                , e <- N.lookupEntry x ctx, Just v <- N.entryValue e -> do
                    let (result, logs) = M.runCheck cs $
                          M.withOptions (\o -> o { N.optRSTTSafe = N.RSTTSafeError }) $
                            Safe.inspect (Safe.argument (N.entryType e) v)
                    (either ((:[]) . N.errorTag) (const []) result,
                      map N.warningTag (M.logWarnings logs)) `shouldBe` expected
              _ -> expectationFailure "ordinary pair elaboration failed"
    probe (choose "Σ (X : U), Unit" "(Unit, unit)" "(U, unit)") "first" rejected
    probe (choose "Σ (x : Unit), U" "(unit, Unit)" "(unit, U)") "second" rejected
    probe (choose "Σ (x : Unit), U" "(unit, Unit)" "(unit, (Unit → Unit))") "second" accepted

  it "restores source settings after a section" $
    run [ident, "#section S", strict, "#end S", "#def old : U := id U Unit"] `shouldBe` accepted
  it "counts through object parameters preceding the final schema" $ do
    let f = "#def f (X : U) (x : X) (Y : U) : Unit := unit"
    run [f, "#def alias : U → Unit := f Unit unit"] `shouldBe` accepted
    run [f, "#def stored : Σ (g : U → Unit), Unit := (f Unit unit, unit)"]
      `shouldBe` ([], ["MetaPrefixWarning"])

  it "prunes only bottom faces, including under abstract families" $ do
    let family face = "#def test (F : U → U) (A : U) (a : A) (x : F A) : F (A [" <> face <> " ↦ a]) := x"
    run [strict, family "BOT"] `shouldBe` accepted
    run [strict, "#def never (s : 2) : TOPE := BOT", family "never 0_2"] `shouldBe` accepted
    run [strict, "#postulate bad (s t : 2) (x : Unit [s === t ↦ unit]) : Unit"]
      `shouldBe` (["TypeErrorRSTT"], ["FreeStandingRestrictionWarning"])
    run [strict, "#def bad : U [BOT ↦ U] := Unit"] `shouldBe` rejected

  it "checks tope arguments forwarded to shapes inside a proof" $ do
    let defs = [strict,
          "#def inside (k : (X : U) → X → Unit) (φ : 2 → TOPE) : Unit := k ((t : 2) → Unit [φ t ↦ unit]) (\\ _ → unit)",
          "#def forward (k : (X : U) → X → Unit) (φ : 2 → TOPE) : Unit := inside k φ"]
        use g = "#def test (k : (X : U) → X → Unit) (s : 2) : Unit := forward k (\\ t → " <> g <> ")"
    run (defs <> [use "0_2 === t"]) `shouldBe` accepted
    run (defs <> [use "s === t"]) `shouldBe` (["TypeErrorRSTT"], ["RSTTShapeDependencyWarning"])

  it "keeps the immediate shape exception local to one restriction" $ do
    run [strict, "#postulate ok (f : (t : 2) → Unit [TOP ↦ unit]) : Unit"] `shouldBe` accepted
    run [strict, "#postulate bad (f : (t : 2) → (Unit [TOP ↦ unit]) [TOP ↦ unit]) : Unit"]
      `shouldBe` (["TypeErrorRSTT"], ["FreeStandingRestrictionWarning"])

  it "preserves a global override across modules and source changes" $ do
    let parse = either (error . T.unpack) id . Syntax.parseModule . T.unlines . ("#lang rzk-1" :)
        files = [("a",parse [ident]), ("b",parse ["#set-option \"rstt-safe\" = \"off\"", "#def bad : U := id U Unit"])]
        checkMode mode = case N.checkModules N.defaultOptions
                 { N.optVerbosity = N.Silent, N.optRSTTSafeOverride = Just mode } files of
          N.Checked _ _ es ws _ _ -> (map N.errorTag es, map N.warningTag ws)
    checkMode N.RSTTSafeError `shouldBe` rejected
    checkMode N.RSTTSafeWarn `shouldBe` ([], ["RSTTSchematicWarning"])
    checkMode N.RSTTSafeOff `shouldBe` accepted

  it "rejects a deferred hole and keeps its location and goal" $ do
    let src = T.unlines ["#lang rzk-1", strict, "#def test : Unit := ?"]
    case Syntax.parseModule src of
      Left err -> expectationFailure (T.unpack err)
      Right m -> case N.checkModules N.defaultOptions
          { N.optVerbosity = N.Silent, N.optHoles = N.HolesDeferred } [("holes", m)] of
        N.Checked _ _ es ws _ hs -> do
          map N.errorTag es `shouldBe` ["TypeErrorRSTT"]
          map N.warningTag ws `shouldBe` ["RSTTHoleWarning"]
          map N.holeGoal hs `shouldBe` ["Unit"]

  -- The shared Σ tree follows happy-glued-equal-names-after-unfolding.
  it "bounds total work across branches of a shared type" $ do
    let tree leaf = ["#def d0 (A : U) : U := " <> leaf] <>
          [ "#def d" <> T.pack (show i) <> " (A : U) : U := Σ (_ : " <> prev <> "), " <> prev
          | i <- [1 .. 30 :: Int], let prev = "d" <> T.pack (show (i - 1)) <> " A" ]
        use = "#postulate test (p : d30 Unit) : Unit"
    run (tree "2 → A" <> [strict, use]) `shouldBe` (["TypeErrorRSTT"], ["RSTTIncompleteWarning"])
    run (tree "2 → A" <> ["#set-option \"warn-shape-dependency\" = \"yes\"", use])
      `shouldBe` ([], ["RSTTIncompleteWarning"])
    run (tree "A" <> ["#set-option \"warn-shape-dependency\" = \"yes\"", use])
      `shouldBe` accepted
    run (tree "A" <> [strict, use]) `shouldBe` accepted

#ifdef LSP_ENABLED
  it "uses NbE by default when rechecking an editor suffix" $ do
    env <- Env.defaultRzkEnv
    let parse = either (error . T.unpack) id . Syntax.parseModule . T.unlines . ("#lang rzk-1" :)
        load state path ds = case Editor.checkEditorModule state (path, parse ds) of
          Left err -> error (diagnosticCode err)
          Right result -> result
        imported body = load (Editor.emptyCheckerState (Env.rzkEnvChecker env)) "a.rzk"
          [ident, "#def old : U := " <> body]
        checkSuffix checkpoint option =
          let result = load (Editor.cachedModuleChecked checkpoint) "b.rzk"
                [option, "#def use : U := old"]
          in (Editor.cachedModuleChecker result == Editor.NbeChecker,
              map diagnosticCode (Editor.cachedModuleDiagnostics result))
        bad = imported "id U Unit"
    checkSuffix bad strict `shouldBe` (True, ["TypeErrorRSTT", "RSTTSchematicWarning"])
    checkSuffix bad "#set-option \"rstt-safe\" = \"off\"" `shouldBe` (True, [])
    checkSuffix (imported "Unit") strict `shouldBe` (True, [])
#endif

  it "checks the kind of a computed binder type before using its contract" $ do
    let assumption = "#postulate test " <> index <> " (x : choose i unit) : Unit"
    run [strict, functions "U", assumption] `shouldBe` rejected
    run [strict, functions "(Unit → Unit)", assumption] `shouldBe` accepted
    run [functions "U", assumption, strict, "#def use : Unit := test 0_2 unit"] `shouldBe` rejected

  it "rechecks an abstracted assumption under the export's policy" $
    run ["#section S", "#assume u : Unit [TOP ↦ unit]", strict,
         "#def test uses (u) : Unit := u", "#set-option \"rstt-safe\" = \"off\"", "#end S"]
      `shouldBe` (["TypeErrorRSTT"], ["FreeStandingRestrictionWarning"])

  it "follows an inductive dependency through an unchecked alias" $
    run ["#data bool := false | true", "#def old : bool := false", strict,
         "#def use : Unit := let x := old in unit"] `shouldBe` rejected
  it "ends the leading binder prefix at a let" $
    run [strict, "#def test : U → Unit := let x := unit in (\\ (A : U) → unit)"]
      `shouldBe` (["TypeErrorRSTT"], ["MetaBinderWarning"])

  -- Adapted from the shape-dependency prototype in Rzk.RSTTSafeSpec.
  it "keeps conversion independent of the shape advisory and safe mode" $ do
    let src = T.unlines
          [ "#lang rzk-1"
          , "#postulate pruned (s : 2) (f : (t : 2) → Unit [let u := s in BOT ↦ unit]) : Unit"
          , "#postulate plain (s : 2) (f : 2 → Unit) : Unit"
          , "#postulate other (s : 2) (f : Unit) : Unit" ]
        compareTypes opts = case Syntax.parseModule src of
          Left err -> error (T.unpack err)
          Right m -> case N.checkModules opts { N.optVerbosity = N.Silent } [("shape.rzk", m)] of
            N.Checked (N.ContextWithScope scope ctx) _ errors warnings _ _ ->
              let ty name = N.entryType . (\x -> N.lookupEntry x ctx) <$> N.lookupNamed name ctx
                  equal x y = Value.conv scope ctx <$> ty x <*> ty y
              in (map N.errorTag errors, map N.warningTag warnings,
                  equal "pruned" "plain", equal "pruned" "other")
    mapM_ (\opts -> compareTypes opts `shouldBe` ([], [], Just True, Just False))
      [ N.defaultOptions, N.defaultOptions { N.optWarnShapeDependency = True }
      , N.defaultOptions { N.optRSTTSafe = N.RSTTSafeError } ]

  describe "a case checked against U in a signature" $ do
    let mixed = "recOR (i === 0_2 ↦ U, i === 1_2 ↦ Unit)"
        decl ty = "#def z " <> index <> " : " <> ty <>
          " := recOR (i === 0_2 ↦ Unit, i === 1_2 ↦ unit)"
        direct = decl mixed
    it "checks the combined result both directly and through an alias" $ do
      run [strict, direct] `shouldBe` rejected
      run [strict, choose "U" "U" "Unit", decl "choose i"] `shouldBe` rejected
      run ["#set-option \"rstt-safe\" = \"warn\"", direct] `shouldBe` ([], ["RSTTSchematicWarning"])
    it "checks nested assumed components and dependencies originally checked with the mode off" $ do
      run [strict, "#postulate z " <> index <> " (p : Σ (x : " <> mixed <> "), Unit) : Unit"]
        `shouldBe` rejected
      run [direct, strict, "#def use : Unit := z 1_2"] `shouldBe` rejected
    it "allows a uniform object signature and a type-valued definition" $ do
      run [strict, "#postulate z " <> index <>
           " : recOR (i === 0_2 ↦ Unit → Unit, i === 1_2 ↦ Unit)"] `shouldBe` accepted
      run [strict, choose "U" "U" "Unit"] `shouldBe` accepted

  describe "computed schematic prefixes" $ do
    let kinds = choose "U" "U" "(Unit → U)"
        objects = choose "U" "Unit" "(Unit → Unit)"
        decl = "#def f " <> index <> " (x : choose i) : Unit := unit"
        store = "#def stored " <> index <> " : Σ (g : choose i → Unit), Unit := (f i, unit)"
        nested = "#def nested " <> index <>
          " : Σ (g : choose i → Unit), Unit := ((\\ (x : choose i) → unit), unit)"
        prefix = (["TypeErrorRSTT"], ["MetaPrefixWarning"])
    it "counts through a case-valued parameter at open and closed indices" $ do
      run [strict, kinds, decl, store] `shouldBe` prefix
      run [strict, kinds, decl, "#def stored : Σ (g : U → Unit), Unit := (f 0_2, unit)"]
        `shouldBe` prefix
      run [strict, objects, decl, store] `shouldBe` accepted
      run [kinds, decl, store] `shouldBe` ([], ["MetaPrefixWarning"])
    it "also checks explicit lambda binders" $ do
      run [strict, kinds, nested] `shouldBe` (["TypeErrorRSTT"], ["MetaBinderWarning"])
      run [strict, objects, nested] `shouldBe` accepted
    it "follows eliminations before inspecting a domain" $ do
      let f = "#def f " <> index <> " (x : choose i unit) : Unit := unit"
          schema = choose "Unit → U" "(\\ _ → U)" "(\\ _ → Unit → U)"
      run [strict, schema, f, "#def stored : Σ (g : U → Unit), Unit := (f 0_2, unit)"]
        `shouldBe` prefix
    it "follows a computed tail of a telescope" $ do
      let family = choose "U" "(U → Unit)" "((Unit → U) → Unit)"
      run [strict, family, "#postulate f " <> index <> " : choose i",
           "#def stored : Σ (g : U → Unit), Unit := (f 0_2, unit)"] `shouldBe` prefix
    it "does not grant a prefix permission on conflicting branch arities" $ do
      let family = choose "U" "(U → Unit)" "(Unit → U → Unit)"
      run [strict, family, "#postulate f " <> index <> " : choose i",
           "#def stored : Σ (g : U → Unit), Unit := (f 0_2, unit)"]
        `shouldBe` (["TypeErrorRSTT"], ["RSTTIncompleteWarning"])

  describe "ordinary parameters used to form shapes" $ do
    let params = "(B : U) (x : B) (q : B → 2 → TOPE) (take : U → Unit)"
        inside = "#def inside " <> params <> " : Unit := take ((t : q x) → Unit)"
        forward = "#def forward " <> params <> " : Unit := inside B x q take"
        caller body = "#def test (B : U) (b : 2 → B) (q : B → 2 → TOPE) " <>
          "(take : U → Unit) (s : 2) : Unit := " <> body
        use name arg = caller (name <> " B (b " <> arg <> ") q take")
        captured = (["TypeErrorRSTT"], ["RSTTShapeDependencyWarning"])
    it "agrees with inlining and propagates the requirement through a call" $ do
      run [strict, caller "take ((t : q (b s)) → Unit)"] `shouldBe` captured
      run [strict, inside, use "inside" "s"] `shouldBe` captured
      run [strict, inside, forward, use "forward" "s"] `shouldBe` captured
      run [strict, inside, forward, use "forward" "0_2"] `shouldBe` accepted
    it "requires independence only for the arguments used in a shape" $ do
      let ignores = "#def ignores (B : U) (x y : B) (q : B → 2 → TOPE) (take : U → Unit) " <>
            ": Unit := take ((t : q y) → Unit)"
      run [strict, ignores, caller "ignores B (b s) (b 0_2) q take"] `shouldBe` accepted
      run [strict, ignores, caller "ignores B (b 0_2) (b s) q take"] `shouldBe` captured
    it "retains requirements across policy changes and in the standalone advisory" $ do
      run [inside, forward, strict, use "forward" "s"] `shouldBe` captured
      run [inside, "#set-option \"warn-shape-dependency\" = \"yes\"", use "inside" "s"]
        `shouldBe` ([], ["RSTTShapeDependencyWarning"])
      run [inside, use "inside" "s"] `shouldBe` accepted
    it "reindexes requirements when closing a section" $ do
      let ds = [strict, "#section S", "#assume B : U", "#assume x : B",
                "#def inside (q : B → 2 → TOPE) (take : U → Unit) : Unit := take ((t : q x) → Unit)",
                "#end S"]
      run (ds <> [use "inside" "s"]) `shouldBe` captured
      run (ds <> [use "inside" "0_2"]) `shouldBe` accepted

    it "follows leading aliases, partial applications and reordered parameters" $ do
      let partial = "#def partial (B : U) : B → (B → 2 → TOPE) → (U → Unit) → Unit := inside B"
          alias = "#def alias : (B : U) → B → (B → 2 → TOPE) → (U → Unit) → Unit := partial"
          swapped = "#def swapped (B : U) (q : B → 2 → TOPE) (x : B) (take : U → Unit) : Unit := " <>
            "let y := x in alias B y q take"
          ds = [strict, inside, partial, alias, swapped]
      run (ds <> [caller "swapped B q (b s) take"]) `shouldBe` captured
      run (ds <> [caller "swapped B q (b 0_2) take"]) `shouldBe` accepted
    it "retains a boundary obligation even after an application is erased" $ do
      let boundary = "#def boundary " <> params <>
            " : Unit := let y := take ((t : 2) → Unit [q x t ↦ unit]) in unit"
      run [strict, boundary, use "boundary" "s"] `shouldBe` captured
      run [strict, boundary, use "boundary" "0_2"] `shouldBe` accepted
    it "does not lose an outstanding requirement through a higher-order consumer" $ do
      let consume = "#def consume (B : U) (g : B → (B → 2 → TOPE) → (U → Unit) → Unit) " <>
            "(x : B) (q : B → 2 → TOPE) (take : U → Unit) : Unit := g x q take"
      run [strict, inside, consume, caller "consume B (inside B) (b s) q take"]
        `shouldBe` (["TypeErrorRSTT"], ["RSTTIncompleteWarning"])
    it "binds the newly abstracted parameters when inspecting an exported shape" $ do
      let ds = [strict, "#section S", "#assume B : U", "#assume x : B",
                "#postulate z (q : B → 2 → TOPE) : (t : q x) → Unit", "#end S"]
      run (ds <> [caller "let a := z B (b s) q in unit"]) `shouldBe` captured
      run (ds <> [caller "let a := z B (b 0_2) q in unit"]) `shouldBe` accepted
    it "does not assign a parameter number to a binder inside type-valued data" $
      run [strict, "#def F (B : U) (q : B → 2 → TOPE) : U := (x : B) → (t : q x) → Unit"]
        `shouldBe` (["TypeErrorRSTT"], ["RSTTIncompleteWarning"])
    -- The telescope follows WeakExtExt in sHoTT, simplicial-hott/03-extension-types.
    it "uses the independence already required of every cube and tope-family actual" $
      run [strict, "#def F : U := (I : CUBE) → (ψ : I → TOPE) → (φ : ψ → TOPE) → " <>
           "((t : ψ) → Unit [φ t ↦ unit]) → Unit"] `shouldBe` accepted
    it "does not reuse a suppressed incomplete check in strict mode" $ do
      let f = "#def f (B : U) (q : B → 2 → TOPE) : Unit := " <>
            "let A : U := (x : B) → (t : q x) → Unit in unit"
      run ["#set-option \"warn-shape-dependency\" = \"yes\"", f,
           "#def alias (B : U) (q : B → 2 → TOPE) : Unit := f B q",
           strict, "#def use (B : U) (q : B → 2 → TOPE) : Unit := alias B q"]
        `shouldBe` (["TypeErrorRSTT"], replicate 2 "RSTTIncompleteWarning")
    it "allows passing a function whose shape requirements follow from its domain" $
      run [strict, "#def family (φ : 2 → TOPE) : U := (t : φ) → Unit",
           "#def use (F : (2 → TOPE) → U) : U := F (\\ _ → TOP)",
           "#def test : U := use family"] `shouldBe` accepted
