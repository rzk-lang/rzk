{-# LANGUAGE OverloadedStrings #-}

-- | Source ranges for errors from the BNFC lexer, layout resolver, and parser.
module Rzk.Parse (parseWithDiagnostics, parseModuleWithDiagnostics) where

import           Control.Exception       (ErrorCall (..), catchJust, evaluate)
import           Data.Bifunctor          (first)
import           Data.List               (isPrefixOf, isSuffixOf)
import qualified Data.Text               as T

import qualified Language.Rzk.Syntax     as Rzk
import qualified Language.Rzk.Syntax.Lex as Lex
import           Rzk.Diagnostic          (Diagnostic (..), diagnoseParseError)
import           Rzk.Location

-- | Also handle the exceptions BNFC throws for unmatched closing delimiters.
parseWithDiagnostics :: FilePath -> T.Text -> IO (Either Diagnostic Rzk.Module)
parseWithDiagnostics path source =
  catchJust layoutError (evaluate (parseModuleWithDiagnostics path source))
    (pure . Left . diagnoseModuleError path source)
  where
    layoutError (ErrorCall msg)
      | "Layout error" `isPrefixOf` msg = Just msg
      | otherwise = Nothing

-- | Like 'Rzk.parseModule', this can throw a layout error. Prefer
-- 'parseWithDiagnostics' when checking user input in IO.
parseModuleWithDiagnostics :: FilePath -> T.Text -> Either Diagnostic Rzk.Module
parseModuleWithDiagnostics path source =
  first (diagnoseModuleError path source . T.unpack) (Rzk.parseModule source)

-- Only scan the tokens again on failure.
diagnoseModuleError :: FilePath -> T.Text -> String -> Diagnostic
diagnoseModuleError path source = locate . diagnoseParseError path
  where
    locate d@Diagnostic { diagnosticLocation = Just loc@(LocationInfo _ (Just line) (Just col)) } =
      scan Nothing (Lex.alexStartPos, '\n', [], Rzk.tryExtractMarkdownCodeBlocks "rzk" source)
      where
        target = (line, col)
        report start end message = d
          { diagnosticLocation = Just (atRange (Just (Lex.posLineCol start, Lex.posLineCol end)) loc)
          , diagnosticMessage = message
          }

        scan prev input@(start, _, _, rest) = case Lex.alexScan input 0 of
          Lex.AlexSkip next _ -> scan prev next
          Lex.AlexToken next@(end, _, _, _) len action
            | Lex.posLineCol start < target ->
                scan (Just (action start end (T.take len rest))) next
            | Lex.posLineCol start == target ->
                unexpected prev start end (T.take len rest) rest
          Lex.AlexError (failure, _, _, _)
            | Lex.posLineCol failure == target -> lexical start failure rest
          -- A literal semicolon has already matched an AlexToken above.
          _ | Just tok <- prev, "before `;'" `isSuffixOf` diagnosticMessage d ->
                incomplete tok
          _ -> d

        -- Alex may have consumed part of an unsuccessful token, e.g. the
        -- hyphen of a possible arrow. A lone '>' fails at its first character.
        lexical start@(Lex.Pn a _ _) (Lex.Pn b _ _) rest =
          let bad | ">=" `T.isPrefixOf` rest = ">="
                  | otherwise = T.take (max 1 (b - a)) rest
              hint | bad == ">=" = ". Write `s ≤ t' for `t >= s'."
                   | otherwise = ""
          in report start (T.foldl' Lex.alexMove start bad)
               ("lexical error at " <> Lex.printPosn start <> ": unexpected `" <> T.unpack bad <> "'" <> hint)

        unexpected prev start end token rest
          | token == "\\", "\\land" `T.isPrefixOf` rest
          , name : _ <- Lex.tokens (T.drop 1 rest), Lex.tokenText name == "land" =
              report start (T.foldl' Lex.alexMove start "\\land")
                ("syntax error at " <> Lex.printPosn start
                  <> ": unexpected `\\land'. Use `∧' or `/\\' for conjunction of topes.")
          | token `elem` [")", "]", ",", ";"]
          , Just tok <- prev, comparison tok = incomplete tok
          | otherwise = report start end (diagnosticMessage d)

        comparison tok = Lex.tokenText tok `elem` ["≤", "<="]
        incomplete tok@(Lex.PT a b _) =
          report a b ("syntax error at " <> Lex.printPosn a <> ": " <> reason <> Lex.prToken tok <> "'")
          where
            reason | comparison tok = "expected a right operand after `"
                   | otherwise = "incomplete command after `"
        incomplete (Lex.Err _) = d
    locate d = d
