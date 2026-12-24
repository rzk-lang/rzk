{-# LANGUAGE OverloadedStrings #-}

-- | Both checkers see @x + y@ as two applications. Recognise a symbolic
-- argument after name resolution, before trying to apply @x@ to it.
module Rzk.Infix (unboundSymbol, message, pointEqualityMessage) where

import           Control.Monad           (guard)
import           Data.Char               (isSymbol)
import           Language.Rzk.Foil.Names (VarIdent, unmarkUnresolved)

-- | Unicode symbols and common ASCII operator punctuation (e.g. @&&@).
-- A bound variable or an explicit hole has no unresolved-name marker.
unboundSymbol :: VarIdent -> Maybe VarIdent
unboundSymbol name = do
  op <- unmarkUnresolved name
  guard (all symbolic (show op))
  pure op
  where
    symbolic c = isSymbol c || c `elem` ("&%:@" :: String)

message :: VarIdent -> String
message op = "undefined variable: " <> show op <> "\n" <> hint
  where
    hint = case op of
      "≥"  -> "For a reversed inequality, write s ≤ t in place of t ≥ s."
      "==" -> "Use = for identity types or ≡ for tope equality."
      "&&" -> "Use ∧ or /\\ for tope conjunction."
      "∗"  -> "Use × or * for a cube product."
      _    -> "Rzk reads x " <> show op <> " y as the application (x " <> show op <> ") y."

pointEqualityMessage :: String
pointEqualityMessage =
  "Use ≡ (or ===) to compare points of a cube. The symbol = forms an identity type."
