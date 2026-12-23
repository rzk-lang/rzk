{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Source ranges for errors from the BNFC lexer, layout resolver, and parser.
module Rzk.Parse (parseWithDiagnostics) where

import           Control.Exception       (ErrorCall (..), catchJust, evaluate)
import           Data.List               (isPrefixOf)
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
      scan (Lex.alexStartPos, '\n', [], Rzk.tryExtractMarkdownCodeBlocks "rzk" source)
      where
        target = (line, col)
        report start end message = d
          { diagnosticLocation = Just (atRange (Just (Lex.posLineCol start, Lex.posLineCol end)) loc)
          , diagnosticMessage = message
          }
        -- Alex may have consumed part of an unsuccessful token, e.g. the
        -- hyphen of a possible arrow. Keep both positions as in Lex.tokens.
        scan input@(start, _, _, rest) = case Lex.alexScan input 0 of
          Lex.AlexSkip next _ -> scan next
          Lex.AlexToken next@(end, _, _, _) _ _
            | Lex.posLineCol start < target -> scan next
            | Lex.posLineCol start == target -> report start end (diagnosticMessage d)
          Lex.AlexError (failure, _, _, _)
            | Lex.posLineCol failure == target ->
                let width = case (start, failure) of
                      (Lex.Pn a _ _, Lex.Pn b _ _) -> max 1 (b - a)
                    bad = T.take width rest
                in report start (T.foldl' Lex.alexMove start bad)
                     ("lexical error at " <> Lex.printPosn start <> ": unexpected `" <> T.unpack bad <> "'")
          _ -> d
    locate d = d
