{-# LANGUAGE OverloadedStrings #-}

-- | Suggested edits for the CLI and the language server.
module Rzk.QuickFix (quickFixes) where

import           Control.Monad           (guard)
import           Data.Functor            (void)
import           Data.Maybe              (maybeToList)
import qualified Data.Text               as T

import qualified Language.Rzk.Syntax     as Rzk
import qualified Language.Rzk.Syntax.Lex as Lex
import           Rzk.Check.Convert       (hintsOf)
import           Rzk.Diagnostic
import           Rzk.Location

-- | Only offer edits for complete source ranges in the checked text.
quickFixes :: T.Text -> Diagnostic -> [QuickFix]
quickFixes source d = maybeToList $ do
  loc <- diagnosticLocation d
  start <- (,) <$> locationLine loc <*> locationColumn loc
  end <- locationEnd loc
  let sourceTerm excluding = do
        (pos@(Lex.Pn a _ _), rest) <- advance start Lex.alexStartPos source
        (Lex.Pn b _ _, _) <- advance end pos rest
        let original = T.take (b - a) rest
        guard (not (any (`T.isInfixOf` original) excluding))
        term <- either (const Nothing) Just (Rzk.parseTerm original)
        pure (pos, term, original)
  case diagnosticCode d of
    "TypeErrorUnboundGreaterEqual" -> do
      (_, term, original) <- sourceTerm ["--", "{-", "```"]
      guard (completeInequality start end source)
      replacement <- reverseInequality term original
      pure (QuickFix "Swap operands and use ≤" start end replacement)
    "TypeErrorPointEquality" -> do
      (pos, Rzk.TypeIdSimple _ lhs rhs, original) <- sourceTerm ["```"]
      (_, leftEnd) <- Rzk.hasPosition lhs
      (rightStart, _) <- Rzk.hasPosition rhs
      [tok] <- pure [t | t <- Lex.tokens original, Lex.tokenText t == "="
                       , leftEnd <= Lex.tokenLineCol t, Lex.tokenLineCol t < rightStart]
      let Lex.Pn offset _ _ = Lex.tokenPosn tok
          (prefix, rest) = T.splitAt offset original
          (line, col) = Lex.posLineCol (T.foldl' Lex.alexMove pos prefix)
      suffix <- T.stripPrefix "=" rest
      checkReplacement (prefix <> "≡" <> suffix) (Rzk.TopeEQ Nothing lhs rhs)
      pure (QuickFix "Use ≡ for point equality" (line, col) (line, col + 1) "≡")
    "SimplificationHint" -> do
      (pos, term, original) <- sourceTerm ["--", "{-", "```"]
      simplify pos term original
    _ -> Nothing

-- Follow the lexer for tab stops and Unicode character offsets.
advance :: (Int, Int) -> Lex.Posn -> T.Text -> Maybe (Lex.Posn, T.Text)
advance target pos@(Lex.Pn _ line col) src = case compare (line, col) target of
  EQ -> Just (pos, src)
  GT -> Nothing
  LT -> do
    (c, rest) <- T.uncons src
    advance target (Lex.alexMove pos c) rest

-- In @a ⊔ t ≥ s@ or @t ≥ f x@ the error can cover just @t ≥ s@ or
-- @t ≥ f@. Check both boundaries before swapping the operands.
completeInequality :: (Int, Int) -> (Int, Int) -> T.Text -> Bool
completeInequality start end source = leftOK && rightOK
  where
    tokens = Lex.tokens (Rzk.tryExtractMarkdownCodeBlocks "rzk" source)
    (before, rest) = span ((< start) . Lex.tokenLineCol) tokens
    leftOK = case reverse before of
      [] -> True
      tok : _ -> Lex.tokenText tok `notElem` ["×", "*", "⊔", "⊓", "≡", "===", "≤", "<="]
    rightOK = case dropWhile ((< end) . Lex.tokenLineCol) rest of
      [] -> True
      tok : _ -> let t = Lex.tokenText tok
                 in "#" `T.isPrefixOf` t || t `elem` [")", "]", "}", ",", ";", "↦", "|->", "∧", "∨", "/\\", "\\/", ":"]

reverseInequality :: Rzk.Term -> T.Text -> Maybe T.Text
reverseInequality (Rzk.App _ (Rzk.App _ lhs (Rzk.Var _ (Rzk.VarIdent _ "≥"))) rhs) src = do
  [before, after] <- pure (T.splitOn "≥" src)
  let replacement = T.strip after <> " ≤ " <> T.strip before
  checkReplacement replacement (Rzk.TopeLEQ Nothing rhs lhs)
  pure replacement
reverseInequality _ _ = Nothing

-- Only replace the binder. Keep the body, including its layout, as written.
simplify :: Lex.Posn -> Rzk.Term -> T.Text -> Maybe QuickFix
simplify pos term src = do
  proposed <- lookup term (hintsOf term)
  (bounds, replacement) <- case proposed of
    Rzk.TypeFun _ p _ -> Just (Rzk.hasPosition p, Rzk.printTree p)
    Rzk.Lambda _ (p : _) _ -> Just (Rzk.hasPosition p, Rzk.printTree p)
    _ -> Nothing
  (start, end) <- bounds
  (p@(Lex.Pn a _ _), rest) <- advance start Lex.alexStartPos src
  (Lex.Pn b _ _, suffix) <- advance end p rest
  let prefix = T.take a src
      text = T.pack replacement
      absolute n = Lex.posLineCol (T.foldl' Lex.alexMove pos (T.take n src))
  checkReplacement (prefix <> text <> suffix) proposed
  pure (QuickFix "Simplify shape restriction" (absolute a) (absolute b) text)

checkReplacement :: T.Text -> Rzk.Term -> Maybe ()
checkReplacement text expected = do
  parsed <- either (const Nothing) Just (Rzk.parseTerm text)
  guard (void parsed == void expected)
