{-# LANGUAGE CPP               #-}
{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Position conversion at the LSP boundary: code points vs UTF-16 units
-- (see issue #303). An astral-plane character such as @𝕀@ counts as one code
-- point but two UTF-16 units, so every position to its right on the same
-- line differs between the two encodings.
module Rzk.PositionEncodingSpec (spec) where

import           Test.Hspec

#ifdef LSP_ENABLED
import qualified Data.Map.Strict                       as Map
import qualified Data.Text                             as T
import           Language.LSP.Protocol.Types           (Position (Position), Range (Range),
                                                        SemanticTokenAbsolute (..))
import qualified Language.LSP.Protocol.Types           as LSP
import           Language.Rzk.VSCode.Handlers          (diagnosticRange, quickFixActions)
import qualified Rzk.Diagnostic                        as D
import           Rzk.Parse                             (parseWithDiagnostics)
import           Rzk.QuickFix                          (quickFixes)
import           Rzk.Location                          (LocationInfo (..), atRange)
import           Language.Rzk.VSCode.PositionEncoding
import           Language.Rzk.VSCode.Tokenize          (tokenizeSyntaxSymbols)

-- | @ab𝕀cd@: code points a0 b1 𝕀2 c3 d4; UTF-16 a0 b1 𝕀2 c4 d5.
astralLine :: T.Text
astralLine = "ab\120128cd"

spec :: Spec
spec = do
  describe "diagnostic ranges" $ do
    let file = LocationInfo Nothing Nothing Nothing
        mark src start end = diagnosticRange src (Just (atRange (Just (start, end)) file))
    it "converts both endpoints of a multiline range to UTF-16" $
      mark "𝕀 f\n  𝕀 x -- comment" (1, 3) (2, 6) `shouldBe`
        Range (Position 0 3) (Position 1 6)
    it "counts each tab as one character in the editor" $
      mark "\t𝕀\tf x" (1, 17) (1, 20) `shouldBe`
        Range (Position 0 4) (Position 0 7)
    it "marks a single token for a point location" $
      diagnosticRange "f missing x" (Just file { locationLine = Just 1, locationColumn = Just 3 }) `shouldBe`
        Range (Position 0 2) (Position 0 9)

  describe "parse error ranges" $ do
    let check src expected = parseWithDiagnostics "/test.rzk" src >>= either
          (\d -> diagnosticRange src (D.diagnosticLocation d) `shouldBe` expected)
          (const (expectationFailure "Expected a parse error"))
    it "keeps the range inside an empty file" $
      check "" (Range (Position 0 0) (Position 0 0))
    it "marks the unfinished command instead of an inserted semicolon" $
      check "#lang rzk-1\n#define unfinished : Unit :=\n"
        (Range (Position 1 26) (Position 1 28))
    it "marks just the hyphen" $
      check "#lang rzk-1\n#def f (t s : 2) : TOPE := (t - s)\n"
        (Range (Position 1 30) (Position 1 31))
    it "accounts for tabs and astral characters in fenced code" $
      check "Example:\n```rzk\n#lang rzk-1\n#def f : U :=\n\t𝕀 - s\n```\n"
        (Range (Position 4 4) (Position 4 5))
    it "marks a closing delimiter at the end of the file" $
      check "#lang rzk-1\n#def f : U := U)"
        (Range (Position 1 15) (Position 1 16))

  describe "quick fixes" $ do
    let doc = LSP.filePathToUri "/test.rzk"
        src = "\t𝕀 t ≥ s"
        loc = atRange (Just ((1, 11), (1, 16))) (LocationInfo (Just "/test.rzk") Nothing Nothing)
        d = D.Diagnostic D.SeverityError "TypeErrorUnboundGreaterEqual" (Just loc) "unbound ≥" Nothing
        snapshot = (src, [(d, fix) | fix <- quickFixes src d])
        actions r kinds text = quickFixActions doc r kinds text snapshot
        cursor c = Range (Position 0 c) (Position 0 c)
    it "uses UTF-16 for the workspace edit and attaches the diagnostic" $
      case actions (cursor 6) (Just [LSP.CodeActionKind_QuickFix]) src of
        [LSP.CodeAction { LSP._edit = Just (LSP.WorkspaceEdit (Just changes) _ _)
                        , LSP._diagnostics = Just [LSP.Diagnostic { LSP._range = marked }] }] -> do
          marked `shouldBe` Range (Position 0 4) (Position 0 9)
          Map.lookup doc changes `shouldBe` Just [LSP.TextEdit marked "s ≤ t"]
        _ -> expectationFailure "expected one quick fix"
    it "offers point equality on either operand and edits only the operator" $ do
      let text = "\t𝕀 t = s"
          err = d { D.diagnosticCode = "TypeErrorPointEquality" }
          checked = (text, [(err, fix) | fix <- quickFixes text err])
          at c = quickFixActions doc (cursor c) Nothing text checked
          edit = LSP.TextEdit (Range (Position 0 6) (Position 0 7)) "≡"
      mapM_ (\c -> case at c of
        [LSP.CodeAction { LSP._edit = Just (LSP.WorkspaceEdit (Just changes) _ _) }] ->
          Map.lookup doc changes `shouldBe` Just [edit]
        _ -> expectationFailure "expected one point equality fix") [4, 6, 8]
      at 9 `shouldBe` []
    it "skips unrelated requests and stale buffers" $ do
      actions (cursor 9) Nothing src `shouldBe` []
      actions (cursor 6) (Just [LSP.CodeActionKind_Refactor]) src `shouldBe` []
      actions (cursor 6) Nothing (src <> " ") `shouldBe` []

  describe "column conversion" $ do
    let als = astralLines astralLine

    it "is the identity before an astral character" $ do
      colToUtf16 als 0 2 `shouldBe` 2
      colFromUtf16 als 0 2 `shouldBe` 2

    it "shifts by one per astral character to the left" $ do
      colToUtf16 als 0 3 `shouldBe` 4
      colToUtf16 als 0 5 `shouldBe` 6
      colFromUtf16 als 0 4 `shouldBe` 3
      colFromUtf16 als 0 6 `shouldBe` 5

    it "maps a column inside a surrogate pair to the character start" $
      colFromUtf16 als 0 3 `shouldBe` 2

    it "keeps the distance past the end of the line" $
      -- The diagnostics code uses column 99 for "to the end of the line".
      colToUtf16 als 0 99 `shouldBe` 100

    it "is the identity on lines without astral characters" $ do
      let alsAscii = astralLines "abcd\nefgh"
      colToUtf16 alsAscii 1 3 `shouldBe` 3
      colFromUtf16 alsAscii 1 3 `shouldBe` 3

    it "round-trips on character boundaries" $ do
      let cols = [0 .. 6]
      [ colFromUtf16 als 0 (colToUtf16 als 0 c) | c <- cols ] `shouldBe` cols

  describe "utf16Length" $
    it "counts an astral character as two units" $
      utf16Length astralLine `shouldBe` 6

  describe "semantic tokens" $ do
    -- @#define f (x : 𝕀) : 𝕀 := x@ — 𝕀 at code points 15 and 20, @:=@ at 22.
    let src = "#lang rzk-1\n#define f (x : \120128) : \120128 := x\n"
        als = astralLines src
        toks = tokensToUtf16 als (tokenizeSyntaxSymbols src)
        spansAt line = [ (_startChar t, _length t) | t <- toks, _line t == line ]

    it "reports the UTF-16 width of an astral token" $
      -- The first 𝕀: same start (nothing astral before it), doubled width.
      spansAt 1 `shouldSatisfy` elem (15, 2)

    it "shifts tokens to the right of an astral character" $ do
      -- The second 𝕀 (code point 20) has one astral character before it,
      -- and @:=@ (code point 22) has two.
      spansAt 1 `shouldSatisfy` elem (21, 2)
      spansAt 1 `shouldSatisfy` elem (24, 2)

    it "does not move tokens on other lines" $
      spansAt 0 `shouldSatisfy` elem (0, 5)   -- #lang
#else
spec :: Spec
spec = describe "position encoding" (pure ())
#endif
