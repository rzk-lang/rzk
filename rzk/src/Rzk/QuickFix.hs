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
  suggest <- case diagnosticCode d of
    "TypeErrorUnboundGreaterEqual" -> Just reverseInequality
    "SimplificationHint"          -> Just simplify
    _                             -> Nothing
  loc <- diagnosticLocation d
  start <- (,) <$> locationLine loc <*> locationColumn loc
  end <- locationEnd loc
  (pos@(Lex.Pn a _ _), rest) <- advance start Lex.alexStartPos source
  (Lex.Pn b _ _, suffix) <- advance end pos rest
  let original = T.take (b - a) rest
  guard (not (any (`T.isInfixOf` original) ["--", "{-", "```"]))
  term <- either (const Nothing) Just (Rzk.parseTerm original)
  (title, replacement, expected) <- suggest term original suffix
  parsed <- either (const Nothing) Just (Rzk.parseTerm replacement)
  guard (void parsed == void expected)
  pure (QuickFix title start end replacement)

-- Follow the lexer for tab stops and Unicode character offsets.
advance :: (Int, Int) -> Lex.Posn -> T.Text -> Maybe (Lex.Posn, T.Text)
advance target pos@(Lex.Pn _ line col) src = case compare (line, col) target of
  EQ -> Just (pos, src)
  GT -> Nothing
  LT -> do
    (c, rest) <- T.uncons src
    advance target (Lex.alexMove pos c) rest

type Suggestion = Rzk.Term -> T.Text -> T.Text -> Maybe (T.Text, T.Text, Rzk.Term)

-- In @t ≥ f x@ the error can cover just @t ≥ f@. Require a delimiter
-- after the right operand and keep the original spelling of both operands.
reverseInequality :: Suggestion
reverseInequality (Rzk.App _ (Rzk.App _ lhs (Rzk.Var _ (Rzk.VarIdent _ "≥"))) rhs) src suffix = do
  guard $ case Lex.tokens suffix of
    [] -> True
    tok : _ -> let t = Lex.tokenText tok
               in "#" `T.isPrefixOf` t || t `elem` [")", "]", "}", ",", ";", "↦", "|->", "∧", "∨", "/\\", "\\/", ":"]
  [before, after] <- pure (T.splitOn "≥" src)
  let replacement = T.strip after <> " ≤ " <> T.strip before
  pure ("Swap operands and use ≤", replacement, Rzk.TopeLEQ Nothing rhs lhs)
reverseInequality _ _ _ = Nothing

simplify :: Suggestion
simplify term _ _ = do
  proposed <- lookup term (hintsOf term)
  pure ("Simplify shape restriction", T.pack (Rzk.printTree proposed), proposed)
