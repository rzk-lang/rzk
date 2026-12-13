-- | Match planning and branch validation shared by the classic and new
-- checkers. The checkers retain their own motive construction and diagnostics.
module Rzk.Data.Match
  ( MatchPlan (..)
  , matchElimKind
  , constructorRolesOf
  , eliminatorRolesOf
  , BranchProblem (..)
  , validateBranches
  ) where

import Control.Monad.Foil      (Name)
import qualified Control.Monad.Foil as Foil
import Data.List               (sortOn)
import Language.Rzk.Foil.Names (TModality (..), VarIdent)
import Rzk.Data.Role

-- | How a match elaborates: which eliminator it targets, and, for induction,
-- which variable scrutinee (if any) to abstract out of the goal when building
-- the motive.
data MatchPlan n
  = MatchRec
  | MatchInd (Maybe (Name n))

matchElimKind :: MatchPlan n -> ElimKind
matchElimKind MatchRec   = ElimRec
matchElimKind MatchInd{} = ElimInd

-- | Constructors of a datatype, sorted by constructor index.
constructorRolesOf
  :: Name n -> [(Name n, DataRole n)] -> [(Name n, DataRole n)]
constructorRolesOf d entries = map snd $ sortOn fst
  [ (idx, (v, role))
  | (v, role@(DataRole d' _ (DataConKind _ idx _ _))) <- entries
  , Foil.nameId d' == Foil.nameId d
  ]

-- | Eliminators of a datatype, sorted by modality and then induction before
-- recursion.
eliminatorRolesOf
  :: Name n -> [(Name n, DataRole n)] -> [(Name n, DataRole n)]
eliminatorRolesOf d entries = map snd $ sortOn fst
  [ (order, (v, role))
  | (v, role@(DataRole d' _ (DataElimKind md _ _ elimKind))) <- entries
  , Foil.nameId d' == Foil.nameId d
  , let modalOrder = case md of
          Id -> 0 :: Int; Op -> 1; Flat -> 2; Sharp -> 3
        elimOrder = case elimKind of ElimInd -> 0 :: Int; ElimRec -> 1
        order = modalOrder * 2 + elimOrder
  ]

data BranchProblem
  = DuplicateBranch VarIdent
  | UnknownBranch VarIdent [VarIdent]
  | MissingBranch VarIdent
  | BranchArity VarIdent Int Int

-- | Check branch coverage and arity. Problems are reported in the order
-- duplicate, unknown, missing, then arity in constructor order.
validateBranches
  :: [(VarIdent, Int)] -> [(VarIdent, Int)] -> Maybe BranchProblem
validateBranches constructors branches =
  case firstDuplicate branchNames of
    Just c -> Just (DuplicateBranch c)
    Nothing
      | c : _ <- filter (`notElem` conNames) branchNames ->
          Just (UnknownBranch c conNames)
      | c : _ <- filter (`notElem` branchNames) conNames ->
          Just (MissingBranch c)
      | (c, expected, actual) : _ <- arityProblems ->
          Just (BranchArity c expected actual)
      | otherwise -> Nothing
  where
    conNames = map fst constructors
    branchNames = map fst branches
    arityProblems =
      [ (c, expected, actual)
      | (c, expected) <- constructors
      , Just actual <- [lookup c branches]
      , actual /= expected
      ]

firstDuplicate :: [VarIdent] -> Maybe VarIdent
firstDuplicate []       = Nothing
firstDuplicate (x : xs)
  | x `elem` xs = Just x
  | otherwise   = firstDuplicate xs
