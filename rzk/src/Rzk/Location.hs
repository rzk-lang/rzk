{-# LANGUAGE PatternSynonyms #-}

-- | Source locations shared by the two checkers.
module Rzk.Location
  ( LocationInfo (LocationInfo, locationFilePath, locationLine, locationColumn, locationEnd)
  , fileLocation
  , atCommandRange
  , atPosition
  , atRange
  ) where

import qualified Data.Foldable           as Foldable
import           Language.Rzk.Foil.Names (RzkPosition (rzkRange))
import qualified Language.Rzk.Syntax     as Rzk

-- | Lines and columns start at one. The end of a BNFC range is exclusive.
data LocationInfo = SourceLocation
  { locationFilePath :: Maybe FilePath
  , locationLine     :: Maybe Int
  , locationColumn   :: Maybe Int
  , locationEnd      :: Maybe (Int, Int)
  } deriving (Eq, Show)

-- | Construct a point location or match the start of any location.
pattern LocationInfo :: Maybe FilePath -> Maybe Int -> Maybe Int -> LocationInfo
pattern LocationInfo path line column <- SourceLocation path line column _
  where LocationInfo path line column = SourceLocation path line column Nothing
{-# COMPLETE LocationInfo #-}

-- | The initial location before checking the first command in a file.
fileLocation :: FilePath -> LocationInfo
fileLocation path = SourceLocation
  { locationFilePath = Just path
  , locationLine = Nothing
  , locationColumn = Nothing
  , locationEnd = Nothing
  }

atPosition :: RzkPosition -> LocationInfo -> LocationInfo
atPosition = atRange . rzkRange

-- | A generated node without a range inherits its enclosing location.
atRange :: Rzk.BNFC'Position -> LocationInfo -> LocationInfo
atRange Nothing loc = loc
atRange (Just ((line, col), end)) loc =
  loc { locationLine = Just line
      , locationColumn = Just col
      , locationEnd = Just end
      }

-- | BNFC combines the first and last symbols of a production. A @#data@
-- declaration can end in several empty productions (e.g. no eliminators
-- after the constructors), so include the ends of its children as well.
atCommandRange :: Rzk.Command -> LocationInfo -> LocationInfo
atCommandRange command = atRange $ case command of
  Rzk.CommandData (Just (start, end)) _ _ _ _ _ ->
    Just (start, Foldable.foldl' extend end command)
  _ -> Rzk.hasPosition command
  where
    extend end Nothing          = end
    extend end (Just (_, end')) = max end end'
