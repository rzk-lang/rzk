{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Source ranges for errors from the BNFC lexer, layout resolver, and parser.
module Rzk.Parse (parseWithDiagnostics) where

import           Control.Exception       (ErrorCall (..), catchJust, evaluate)
import           Data.List               (isPrefixOf, isSuffixOf)
import qualified Data.Text               as T

import qualified Language.Rzk.Syntax     as Rzk
import qualified Language.Rzk.Syntax.Lex as Lex
import           Rzk.Diagnostic          (Diagnostic (..), diagnoseParseError)
import           Rzk.Location

-- | Parse the same source as 'Rzk.parseModule'. Only inspect the tokens
-- again on failure, starting from the error reported by the parser.
parseWithDiagnostics :: FilePath -> T.Text -> IO (Either Diagnostic Rzk.Module)
parseWithDiagnostics path source =
  catchJust layoutError (evaluate (Rzk.parseModule source)) (pure . Left) >>= \case
    Right m -> pure (Right m)
    Left message -> pure (Left (locate (diagnoseParseError path (T.unpack message))))
  where
    -- BNFC throws for an unmatched closing delimiter.
    layoutError (ErrorCall msg)
      | "Layout error" `isPrefixOf` msg = Just (T.pack msg)
      | otherwise = Nothing

    locate d@Diagnostic { diagnosticLocation = Just loc@(LocationInfo _ (Just line) (Just col)) } =
      scan Nothing (Lex.alexStartPos, '\n', [], Rzk.tryExtractMarkdownCodeBlocks "rzk" source)
      where
        target = (line, col)
        report start end message = d
          { diagnosticLocation = Just (atRange (Just (Lex.posLineCol start, Lex.posLineCol end)) loc)
          , diagnosticMessage = message
          }

        -- Alex may have consumed part of an unsuccessful token, e.g. the
        -- hyphen of a possible arrow. Keep both positions as in Lex.tokens.
        scan prev input@(start, _, _, rest) = case Lex.alexScan input 0 of
          Lex.AlexSkip next _ -> scan prev next
          Lex.AlexToken next@(end, _, _, _) len action
            | Lex.posLineCol start < target ->
                scan (Just (action start end (T.take len rest))) next
            | Lex.posLineCol start == target -> report start end (diagnosticMessage d)
          Lex.AlexError (failure, _, _, _)
            | Lex.posLineCol failure == target ->
                let width = case (start, failure) of
                      (Lex.Pn a _ _, Lex.Pn b _ _) -> max 1 (b - a)
                    bad = T.take width rest
                in report start (T.foldl' Lex.alexMove start bad)
                     ("lexical error at " <> Lex.printPosn start <> ": unexpected `" <> T.unpack bad <> "'")
          -- Layout can insert a separator past the end of the line.
          -- A literal semicolon has already matched an AlexToken above.
          _ | Just tok@(Lex.PT a b _) <- prev
            , "before `;'" `isSuffixOf` diagnosticMessage d ->
                report a b ("syntax error at " <> Lex.printPosn a
                  <> ": incomplete command after `" <> Lex.prToken tok <> "'")
          _ -> d
    locate d = d
