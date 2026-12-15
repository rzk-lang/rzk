{-# LANGUAGE LambdaCase #-}
-- | The tope solver, on first-order topes.
--
-- A tope is read off a value into 'Tope', a first-order syntax with no
-- binders and scope-indexed free names, whose equality is structural and whose
-- ordering keys a set. The solver is the saturation solver of
-- "Rzk.TypeCheck.Eval" (Riehl and Shulman's tope logic, the lattice
-- operations on the intervals, and the cover of a disjunction by
-- alternatives), made pure. The context caches its saturation lazily.
--
-- The modal layer (topes assumed under a modality, locks, and ex falso
-- across modalities) follows Islam Talipov's modal topes in the classic
-- checker, including inversion under @ᵒᵖ@.
module Rzk.Check.Topes
  ( -- * Topes
    Cube (..)
  , Point (..)
  , Tope (..)
  , cubeOf
  , pointFirst
  , pointSecond
  , topeAnd
  , topeOr
  , ModalTope (..)
  , plainTope
  , isAccessible
    -- * The tope context
  , TopeContext
  , emptyTopeContext
  , contextTopes
  , accessibleTopes
  , assume
  , assumeDiscrete
  , applyModality
    -- * Queries
  , entails
  , entailsBottom
  , entailsUnion
  , entailedBy
  , disjoint
  , equivalent
  , topesEntail
  , alternatives
  , inAlternatives
  ) where

import           Control.Monad.Foil      (Name, sinkabilityProof)
import qualified Control.Monad.Foil      as Foil
import           Data.List               (nub, tails)

import qualified Data.Set                as Set

import           Language.Rzk.Foil.Names (VarIdent)
import           Rzk.Check.Modality

-- * Topes

-- | A cube, as far as the solver tells cubes apart.
data Cube
  = KUnit
  | K2
  | KI
  | KProd Cube Cube
  | KOther
    -- ^ a cube the solver has no rules for: a neutral one, or a modal one
  deriving (Eq, Ord, Show)

-- | A point of a cube. Evaluation has normalised it: a projection applies
-- only to a neutral, the lattice operations only to points that are not
-- endpoints, and a flip only to a neutral.
data Point n
  = PVar !(Name n) !Cube
    -- ^ a variable, with its cube
  | PStar
  | P2_0
  | P2_1
  | PI_0
  | PI_1
  | PPair (Point n) (Point n)
  | PFst (Point n)
  | PSnd (Point n)
  | PSup (Point n) (Point n)
  | PInf (Point n) (Point n)
  | PFlip (Point n)
  | PUnflip (Point n)
  | PModApp TModality (Point n)
  | PModExtract TModality TModality (Point n)
  | PApp !Cube (Point n) (Point n)
    -- ^ a neutral application, with its cube
  | PHole (Maybe VarIdent)
  | POpaque String
    -- ^ a point the solver cannot read (an elimination it has no rule for),
    -- keyed by a fingerprint of its term, so that equal values read back equal
  deriving (Eq, Ord, Show)

-- | A tope.
data Tope n
  = TTop
  | TBot
  | TEq (Point n) (Point n)
  | TLeq (Point n) (Point n)
  | TAnd (Tope n) (Tope n)
  | TOr (Tope n) (Tope n)
  | TInv (Tope n)
  | TUninv (Tope n)
  | TModal TModality (Tope n)
  | TModApp TModality (Tope n)
  | TExtract TModality TModality (Tope n)
  | TNeutral (Point n)
    -- ^ a tope family applied, or a tope variable: a neutral point of the
    -- tope universe
  | THole (Maybe VarIdent)
  deriving (Eq, Ord, Show)

-- | The cube of a point.
cubeOf :: Point n -> Cube
cubeOf = \case
  PVar _ c       -> c
  PStar          -> KUnit
  P2_0           -> K2
  P2_1           -> K2
  PI_0           -> KI
  PI_1           -> KI
  PPair l r      -> KProd (cubeOf l) (cubeOf r)
  PFst p         -> case cubeOf p of { KProd a _ -> a; _ -> KOther }
  PSnd p         -> case cubeOf p of { KProd _ b -> b; _ -> KOther }
  PSup l r       -> interval (cubeOf l) (cubeOf r)
  PInf l r       -> interval (cubeOf l) (cubeOf r)
  PFlip _        -> KOther
  PUnflip _      -> KOther
  PModApp{}      -> KOther
  PModExtract{}  -> KOther
  PApp c _ _     -> c
  PHole _        -> KOther
  POpaque _      -> KOther
  where
    interval K2 K2 = K2
    interval KI KI = KI
    interval KI K2 = KI
    interval K2 KI = KI
    interval _ _         = KOther

-- | The first component of a point of a product cube.
pointFirst :: Point n -> Point n
pointFirst (PPair a _) = a
pointFirst p           = PFst p

pointSecond :: Point n -> Point n
pointSecond (PPair _ b) = b
pointSecond p           = PSnd p

-- | Conjunction, with ⊥ absorbing and ⊤ dropped.
topeAnd :: Tope n -> Tope n -> Tope n
topeAnd TBot _ = TBot
topeAnd _ TBot = TBot
topeAnd TTop r = r
topeAnd l TTop = l
topeAnd l r    = TAnd l r

-- | Disjunction, with ⊥ dropped.
topeOr :: Tope n -> Tope n -> Tope n
topeOr TBot r = r
topeOr l TBot = l
topeOr l r    = TOr l r

isLatticePoint :: Point n -> Bool
isLatticePoint PSup{} = True
isLatticePoint PInf{} = True
isLatticePoint _      = False

-- | A tope, together with the modalities under which it is available: the
-- lock accumulated since it was assumed, and the modality it was assumed
-- at.
data ModalTope n = ModalTope
  { tModAccum :: TModality
  , tModVar   :: TModality
  , tTope     :: Tope n
  } deriving (Eq, Ord, Show)

instance Foil.Sinkable Point where
  sinkabilityProof rename = \case
    PVar x c      -> PVar (rename x) c
    PStar         -> PStar
    P2_0          -> P2_0
    P2_1          -> P2_1
    PI_0          -> PI_0
    PI_1          -> PI_1
    PPair l r     -> PPair (sinkabilityProof rename l) (sinkabilityProof rename r)
    PFst p        -> PFst (sinkabilityProof rename p)
    PSnd p        -> PSnd (sinkabilityProof rename p)
    PSup l r      -> PSup (sinkabilityProof rename l) (sinkabilityProof rename r)
    PInf l r      -> PInf (sinkabilityProof rename l) (sinkabilityProof rename r)
    PFlip p       -> PFlip (sinkabilityProof rename p)
    PUnflip p     -> PUnflip (sinkabilityProof rename p)
    PModApp md p  -> PModApp md (sinkabilityProof rename p)
    PModExtract app inn p -> PModExtract app inn (sinkabilityProof rename p)
    PApp c f a    -> PApp c (sinkabilityProof rename f) (sinkabilityProof rename a)
    PHole m       -> PHole m
    POpaque s     -> POpaque s

instance Foil.Sinkable Tope where
  sinkabilityProof rename = \case
    TTop          -> TTop
    TBot          -> TBot
    TEq l r       -> TEq (sinkabilityProof rename l) (sinkabilityProof rename r)
    TLeq l r      -> TLeq (sinkabilityProof rename l) (sinkabilityProof rename r)
    TAnd l r      -> TAnd (sinkabilityProof rename l) (sinkabilityProof rename r)
    TOr l r       -> TOr (sinkabilityProof rename l) (sinkabilityProof rename r)
    TInv t        -> TInv (sinkabilityProof rename t)
    TUninv t      -> TUninv (sinkabilityProof rename t)
    TModal md t   -> TModal md (sinkabilityProof rename t)
    TModApp md t  -> TModApp md (sinkabilityProof rename t)
    TExtract app inn t -> TExtract app inn (sinkabilityProof rename t)
    TNeutral p    -> TNeutral (sinkabilityProof rename p)
    THole m       -> THole m

instance Foil.Sinkable ModalTope where
  sinkabilityProof rename mt = mt { tTope = sinkabilityProof rename (tTope mt) }

plainTope :: Tope n -> ModalTope n
plainTope = ModalTope Id Id

isAccessible :: ModalTope n -> Bool
isAccessible mt = coe (tModVar mt) (tModAccum mt)

filterAccessible :: [ModalTope n] -> [ModalTope n]
filterAccessible = filter isAccessible

partitionAccessible :: [ModalTope n] -> ([ModalTope n], [ModalTope n])
partitionAccessible topes = (filter isAccessible topes, filter (not . isAccessible) topes)

topesOf :: [ModalTope n] -> [Tope n]
topesOf = map tTope . filterAccessible

-- * The tope context

-- | The assumed topes and what the solver derives from them. The derived
-- parts are lazy: the alternatives of a disjunctive context, whether the
-- context is contradictory, and its saturation are computed by the first
-- query that needs them.
data TopeContext n = TopeContext
  { tcTopes         :: [ModalTope n]
    -- ^ the assumed topes, newest first
  , tcDiscrete      :: [ModalTope n]
    -- ^ the discreteness axioms of the flat cube variables in scope
  , tcAlternatives  :: [[ModalTope n]]
    -- ^ the context split at its disjunctions
  , tcEntailsBottom :: Bool
  , tcSaturated     :: [SaturatedTopes n]
    -- ^ each alternative saturated
  }

-- | Keep the assumptions available for a modal goal, which shifts their
-- locks and recomputes the consequences in the new context.
data SaturatedTopes n = SaturatedTopes [ModalTope n] [ModalTope n]

instance Foil.Sinkable SaturatedTopes where
  sinkabilityProof rename (SaturatedTopes assumptions derived) =
    SaturatedTopes (map (sinkabilityProof rename) assumptions) (map (sinkabilityProof rename) derived)

instance Foil.Sinkable TopeContext where
  sinkabilityProof rename tc = tc
    { tcTopes = map (sinkabilityProof rename) (tcTopes tc)
    , tcDiscrete = map (sinkabilityProof rename) (tcDiscrete tc)
    , tcAlternatives = map (map (sinkabilityProof rename)) (tcAlternatives tc)
    , tcEntailsBottom = tcEntailsBottom tc
    , tcSaturated = map (sinkabilityProof rename) (tcSaturated tc)
    }

-- | The empty context: ⊤ holds under every modality.
emptyTopeContext :: TopeContext n
emptyTopeContext = refresh TopeContext
  { tcTopes =
      [ ModalTope Id Id    TTop
      , ModalTope Id Flat  TTop
      , ModalTope Id Op    TTop
      , ModalTope Id Sharp TTop ]
  , tcDiscrete = []
  , tcAlternatives = []
  , tcEntailsBottom = False
  , tcSaturated = []
  }

-- | Recompute the derived parts, lazily.
refresh :: TopeContext n -> TopeContext n
refresh tc = tc
  { tcAlternatives = alternativesOf (tcTopes tc)
  , tcEntailsBottom = entailsFrom tc (tcTopes tc) TBot
  , tcSaturated = saturateForEntailment (tcDiscrete tc) (tcTopes tc)
  }
  where
    alternativesOf topes = map nub (simplifyLHSwithDisjunctions topes)

-- | The assumed topes, newest first, with their modalities.
contextTopes :: TopeContext n -> [ModalTope n]
contextTopes = tcTopes

-- | The assumed topes that are available at the current lock.
accessibleTopes :: TopeContext n -> [Tope n]
accessibleTopes = topesOf . tcTopes

-- | Assume a tope. A tope that says nothing new (a reflexive equation, or
-- one already assumed) leaves the context as it is, so that the derived
-- parts stay shared.
assume :: Tope n -> TopeContext n -> TopeContext n
assume tope tc
  | noNewInformation = tc
  | otherwise = refresh tc { tcTopes = mt : tcTopes tc }
  where
    mt = plainTope tope
    noNewInformation = case tope of
      TTop           -> True
      TEq x y | x == y -> True
      _              -> mt `elem` tcTopes tc

-- | Add a discreteness axiom, available at every lock since the point is flat.
assumeDiscrete :: Tope n -> TopeContext n -> TopeContext n
assumeDiscrete tope tc = refresh tc { tcDiscrete = plainTope tope : tcDiscrete tc }

-- | Accumulate a lock over the assumed topes.
applyModality :: TModality -> TopeContext n -> TopeContext n
applyModality Id tc = tc
applyModality md tc = refresh tc { tcTopes = shiftTopes md (tcTopes tc) }

shiftTopes :: TModality -> [ModalTope n] -> [ModalTope n]
shiftTopes md = map (\mt -> mt { tModAccum = comp (tModAccum mt) md })

-- * Queries

-- | Does the context entail the tope?
entails :: TopeContext n -> Tope n -> Bool
entails tc goal = all (\topes -> solveRHS (tcDiscrete tc) topes goal) (tcSaturated tc)

-- | Is the context contradictory?
entailsBottom :: TopeContext n -> Bool
entailsBottom = tcEntailsBottom

-- | Does the context entail the disjunction of the topes: is every point
-- of the context covered by one of them?
entailsUnion :: TopeContext n -> [Tope n] -> Bool
entailsUnion tc topes = entails tc (foldr topeOr TBot topes)

-- | Does the tope entail the conjunction of the context's accessible topes?
entailedBy :: TopeContext n -> Tope n -> Bool
entailedBy tc tope = entailsFrom tc [plainTope tope] (foldr topeAnd TTop (accessibleTopes tc))

-- | Is the tope disjoint from the context: does assuming it make the
-- context contradictory?
disjoint :: TopeContext n -> Tope n -> Bool
disjoint tc tope = entailsFrom tc (plainTope tope : tcTopes tc) TBot

-- | Are two topes equivalent on their own, under the context's
-- discreteness axioms?
equivalent :: TopeContext n -> Tope n -> Tope n -> Bool
equivalent tc l r = l == r || (topesEntail tc [l] r && topesEntail tc [r] l)

-- | Do the topes alone (with the discreteness axioms) entail the goal?
topesEntail :: TopeContext n -> [Tope n] -> Tope n -> Bool
topesEntail tc topes = entailsFrom tc (map plainTope topes)

-- | The alternatives of a disjunctive context, each as the context with
-- that alternative assumed instead; a context with one alternative has
-- none to split.
alternatives :: TopeContext n -> [TopeContext n]
alternatives tc = case tcAlternatives tc of
  [_] -> []
  alts -> [ refresh tc { tcTopes = alt } | alt <- alts ]

-- | Does a check hold in every alternative of the context? A context with
-- one alternative runs the check once, on itself.
inAlternatives :: TopeContext n -> (TopeContext n -> Bool) -> Bool
inAlternatives tc check = case alternatives tc of
  []   -> check tc
  alts -> all check alts

-- | Entailment from the given topes, with the context's discreteness
-- axioms.
entailsFrom :: TopeContext n -> [ModalTope n] -> Tope n -> Bool
entailsFrom tc modalTopes goal =
  all (\topes -> solveRHS (tcDiscrete tc) topes goal) (saturateForEntailment (tcDiscrete tc) modalTopes)

-- * Saturation

-- | The preprocessing before a search: dedup, split off the context's
-- disjunctions, and saturate each alternative.
saturateForEntailment :: [ModalTope n] -> [ModalTope n] -> [SaturatedTopes n]
saturateForEntailment discrete modalTopes =
  concatMap saturate (simplifyLHSwithDisjunctions (nub (modalTopes <> discrete)))
  where
    saturate = map saturateAlternative . simplifyLHSwithDisjunctions . saturateInv

saturateAlternative :: [ModalTope n] -> SaturatedTopes n
saturateAlternative assumptions =
  SaturatedTopes assumptions (saturateTopes (saturateBottom assumptions))

saturateTopes :: [ModalTope n] -> [ModalTope n]
saturateTopes topes = saturated <> inaccessible
  where
    (accessible, inaccessible) = partitionAccessible topes
    saturated = saturateWith
      (\new old -> map plainTope (generateTopes (map tTope new) (map tTope old)))
      accessible

-- | Transport facts between the current context and the opposite one.
saturateInv :: [ModalTope n] -> [ModalTope n]
saturateInv topes
  | all (\mt -> tModAccum mt == Id && tModVar mt == Id) topes = topes
  | otherwise = topes <> nub (filter (`notElem` topes) (inverted <> uninverted))
  where
    inverted =
      [ ModalTope (tModAccum mt) Op (extractTope Id Op (invert (tTope mt)))
      | mt <- topes, isAccessible mt || coe (tModVar mt) Id ]
    uninverted =
      [ ModalTope acc' md (uninvert (boxTope phi))
      | ModalTope acc md phi <- topes
      , let acc' = comp acc Op
      , coe md acc' ]

extractTope :: TModality -> TModality -> Tope n -> Tope n
extractTope _ inn (TModApp md t) | md == inn = t
extractTope app inn t = TExtract app inn t

-- | Reintroducing an extracted opposite recovers the original modal tope.
boxTope :: Tope n -> Tope n
boxTope (TExtract _ Op t) = t
boxTope t = TModApp Op t

invert :: Tope n -> Tope n
invert (TUninv t) = t
invert t = case t of
  TTop -> underOp TTop
  TBot -> underOp TBot
  TAnd l r -> distribute topeAnd l r
  TOr l r -> distribute topeOr l r
  TEq l r -> reflect TEq l r
  TLeq l r -> reflect TLeq l r
  _ -> TInv t
  where
    underOp = boxTope
    distribute mk l r = underOp (mk (extractTope Id Op (invert l)) (extractTope Id Op (invert r)))
    reflect mk l r = underOp (mk (flipPayload r) (flipPayload l))

uninvert :: Tope n -> Tope n
uninvert (TInv t) = t
uninvert (TModApp Op t) = case t of
  TTop -> TTop
  TBot -> TBot
  TAnd l r -> topeAnd (unbox l) (unbox r)
  TOr l r -> topeOr (unbox l) (unbox r)
  TEq l r -> TEq (unflipPayload r) (unflipPayload l)
  TLeq l r -> TLeq (unflipPayload r) (unflipPayload l)
  _ -> TUninv (TModApp Op t)
  where
    unbox = uninvert . boxTope
uninvert t = TUninv t

flipPayload :: Point n -> Point n
flipPayload (PUnflip p) = case p of
  PModApp Op q -> q
  _ -> PModExtract Id Op p
flipPayload p = case oppositeEndpoint p of
  Just q -> q
  Nothing -> PModExtract Id Op (PFlip p)

unflipPayload :: Point n -> Point n
unflipPayload (PModExtract _ Op (PFlip p)) = p
unflipPayload p = case oppositeEndpoint p of
  Just q -> q
  Nothing -> PUnflip (PModApp Op p)

oppositeEndpoint :: Point n -> Maybe (Point n)
oppositeEndpoint = \case
  P2_0 -> Just P2_1
  P2_1 -> Just P2_0
  PI_0 -> Just PI_1
  PI_1 -> Just PI_0
  _ -> Nothing

-- | Ex falso for ⊥, lifted across modalities: a contradiction among the
-- topes available at the identity modality entails @_μ ⊥@ at every lock
-- where an available tope was hidden.
saturateBottom :: [ModalTope n] -> [ModalTope n]
saturateBottom modalTopes
  | null droppedAccums = modalTopes
  | botDerivable       = modalTopes <> fresh
  | otherwise          = modalTopes
  where
    idAccessible  = filter (\mt -> coe (tModVar mt) Id) modalTopes
    droppedAccums = nub [ tModAccum mt | mt <- idAccessible, not (isAccessible mt) ]
    atIdentity = [mt { tModAccum = Id } | mt <- idAccessible]
    botDerivable = all (elem TBot . saturateWith generateTopes . map tTope)
      (simplifyLHSwithDisjunctions atIdentity)
    fresh = [ mt
            | acc <- droppedAccums
            , let mt = ModalTope acc acc TBot
            , mt `notElem` modalTopes ]

-- | Saturate a set under a step that derives new elements from the new
-- and the old ones, until nothing new comes.
saturateWith :: Ord a => ([a] -> [a] -> [a]) -> [a] -> [a]
saturateWith step zs = go (nubOrd zs) [] (Set.fromList zs)
  where
    go lastNew xs seen
      | null new  = lastNew
      | otherwise = lastNew <> go new xs' seen'
      where
        xs' = lastNew <> xs
        new = filter (`Set.notMember` seen) (nubOrd (step lastNew xs))
        seen' = foldr Set.insert seen new
    nubOrd = Set.toList . Set.fromList

generateTopes :: [Tope n] -> [Tope n] -> [Tope n]
generateTopes newTopes oldTopes
  | TBot `elem` newTopes = []
  | TEq P2_0 P2_1 `elem` newTopes = [TBot]
  | TEq PI_0 PI_1 `elem` newTopes = [TBot]
  | length oldTopes > 100 = []    -- FIXME
  | otherwise = concat
      [  -- symmetry EQ
        [ TEq y x | TEq x y <- newTopes ]
        -- transitivity EQ (1)
      , [ TEq x z
        | TEq x y : newTopes' <- tails newTopes
        , TEq y' z <- newTopes' <> oldTopes
        , y == y' ]
        -- transitivity EQ (2)
      , [ TEq x z
        | TEq y z : newTopes' <- tails newTopes
        , TEq x y' <- newTopes' <> oldTopes
        , y == y' ]

        -- transitivity LEQ (1)
      , [ TLeq x z
        | TLeq x y : newTopes' <- tails newTopes
        , TLeq y' z <- newTopes' <> oldTopes
        , y == y' ]
        -- transitivity LEQ (2)
      , [ TLeq x z
        | TLeq y z : newTopes' <- tails newTopes
        , TLeq x y' <- newTopes' <> oldTopes
        , y == y' ]

        -- antisymmetry LEQ
      , [ TEq x y
        | TLeq x y : newTopes' <- tails newTopes
        , TLeq y' x' <- newTopes' <> oldTopes
        , y == y'
        , x == x' ]

        -- transitivity EQ-LEQ (1)
      , [ TLeq x z
        | TEq y z : newTopes' <- tails newTopes
        , TLeq x y' <- newTopes' <> oldTopes
        , y == y' ]
        -- transitivity EQ-LEQ (2)
      , [ TLeq x z
        | TEq x y : newTopes' <- tails newTopes
        , TLeq y' z <- newTopes' <> oldTopes
        , y == y' ]
        -- transitivity EQ-LEQ (3)
      , [ TLeq x z
        | TLeq y z : newTopes' <- tails newTopes
        , TEq x y' <- newTopes' <> oldTopes
        , y == y' ]
        -- transitivity EQ-LEQ (4)
      , [ TLeq x z
        | TLeq x y : newTopes' <- tails newTopes
        , TEq y' z <- newTopes' <> oldTopes
        , y == y' ]

        -- a point below 0 or above 1 is that endpoint
      , [ TEq x y | TLeq x y@P2_0 <- newTopes ]
      , [ TEq x y | TLeq x@P2_1 y <- newTopes ]
      , [ TEq x y | TLeq x y@PI_0 <- newTopes ]
      , [ TEq x y | TLeq x@PI_1 y <- newTopes ]

        -- subtyping 2 <: 𝕀: endpoints and order of 2 lift to 𝕀
      , [ TEq x PI_0 | TEq x P2_0 <- newTopes ]
      , [ TEq PI_0 x | TEq P2_0 x <- newTopes ]
      , [ TEq x PI_1 | TEq x P2_1 <- newTopes ]
      , [ TEq PI_1 x | TEq P2_1 x <- newTopes ]
      , [ TLeq x PI_0 | TLeq x P2_0 <- newTopes ]
      , [ TLeq PI_0 x | TLeq P2_0 x <- newTopes ]
      , [ TLeq x PI_1 | TLeq x P2_1 <- newTopes ]
      , [ TLeq PI_1 x | TLeq P2_1 x <- newTopes ]

      , [ TLeq a c | TLeq (PSup a _) c <- newTopes ]
      , [ TLeq b c | TLeq (PSup _ b) c <- newTopes ]
      , [ TLeq c a | TLeq c (PInf a _) <- newTopes ]
      , [ TLeq c b | TLeq c (PInf _ b) <- newTopes ]

        -- an equation between lattice points gives the two inequalities,
        -- which feed the sup and inf rules above
      , [ leq
        | TEq x y <- newTopes
        , isLatticePoint x || isLatticePoint y
        , leq <- [TLeq x y, TLeq y x] ]
      ]

-- | The lemmas about points that a disjunctive goal may case on: a point of
-- the unit cube is its point, and two points of @2@ are comparable.
generateTopesForPoints :: [Point n] -> [Tope n]
generateTopesForPoints points = concat (topes <> stars)
  where
    endpoints = [P2_0, P2_1, PI_0, PI_1]
    pairs = nub
      [ (x, y)
      | x : points' <- tails (filter (`notElem` endpoints) points)
      , y <- points'
      , x /= y ]
    stars = [ [TEq x PStar] | x <- points, cubeOf x == KUnit ]
    topes =
      [ [TOr (TLeq x y) (TLeq y x)]
      | (x, y) <- pairs
      , cubeOf x == K2, cubeOf y == K2 ]

allTopePoints :: Tope n -> [Point n]
allTopePoints = nub . foldMap subPoints . nub . topePoints

topePoints :: Tope n -> [Point n]
topePoints = \case
  TAnd l r -> topePoints l <> topePoints r
  TOr l r  -> topePoints l <> topePoints r
  TEq x y  -> [x, y]
  TLeq x y -> [x, y]
  _        -> []

subPoints :: Point n -> [Point n]
subPoints = \case
  p@(PPair x y) -> p : foldMap subPoints [x, y]
  p@PVar{}      -> [p]
  p -> case cubeOf p of
    KUnit -> [p]
    K2    -> [p]
    _        -> []

-- * Simplifying the left-hand side

-- | Simplify the context, splitting disjunctions into alternatives.
simplifyLHSwithDisjunctions :: [ModalTope n] -> [[ModalTope n]]
simplifyLHSwithDisjunctions topes = map nub $ case topes of
  [] -> [[]]
  ModalTope _ _ TTop : topes' -> simplifyLHSwithDisjunctions topes'
  t@(ModalTope _ _ TBot) : _ | isAccessible t -> [[t]]
  ModalTope mAcc mVar (TAnd l r) : topes' ->
    simplifyLHSwithDisjunctions (ModalTope mAcc mVar l : ModalTope mAcc mVar r : topes')
  t@(ModalTope mAcc mVar (TOr l r)) : topes'
    | isAccessible t ->
        simplifyLHSwithDisjunctions (ModalTope mAcc mVar l : topes')
          <> simplifyLHSwithDisjunctions (ModalTope mAcc mVar r : topes')
  ModalTope mAcc mVar (TEq (PPair x y) (PPair x' y')) : topes' ->
    simplifyLHSwithDisjunctions
      (ModalTope mAcc mVar (TEq x x') : ModalTope mAcc mVar (TEq y y') : topes')
  ModalTope mAcc mVar (TModal md inTope) : topes' ->
    simplifyLHSwithDisjunctions (ModalTope mAcc (comp mVar md) inTope : topes')
  t : topes' -> map (t :) (simplifyLHSwithDisjunctions topes')

-- * Solving the right-hand side

-- | Search a saturated context for the goal.
solveRHS :: [ModalTope n] -> SaturatedTopes n -> Tope n -> Bool
solveRHS discrete saturated@(SaturatedTopes assumptions derived) goal =
  let topes = topesOf derived
  in case goal of
    _ | TBot `elem` topes -> True
    TTop -> True
    TModal md inTope ->
      all (\shifted -> solveRHS discrete shifted inTope)
        (saturateForEntailment discrete (shiftTopes md assumptions))
    TEq (PPair x y) (PPair x' y') ->
      solveRHS discrete saturated (TAnd (TEq x x') (TEq y y'))
    TEq l@(PPair x y) r | KProd _ _ <- cubeOf l ->
      solveRHS discrete saturated (TAnd (TEq x (pointFirst r)) (TEq y (pointSecond r)))
    TEq l r@(PPair x y) | KProd _ _ <- cubeOf r ->
      solveRHS discrete saturated (TAnd (TEq (pointFirst l) x) (TEq (pointSecond l) y))
    TEq P2_0 PI_0 -> True
    TEq PI_0 P2_0 -> True
    TEq P2_1 PI_1 -> True
    TEq PI_1 P2_1 -> True
    TEq l r
      | l == r -> True
      | goal `elem` topes -> True
      | TEq r l `elem` topes -> True
      | otherwise -> case (cubeOf l, cubeOf r) of
          (KUnit, KUnit) -> True
          -- antisymmetry proves an equation between lattice points
          _ | isLatticePoint l || isLatticePoint r ->
                solveRHS discrete saturated (TAnd (TLeq l r) (TLeq r l))
          _ -> False
    TLeq l r
      | l == r -> True
      | goal `elem` topes -> True
      | solveTopes topes (TEq l r) -> True
      | solveTopes topes (TEq l P2_0) -> True
      | solveTopes topes (TEq l PI_0) -> True
      | solveTopes topes (TEq r P2_1) -> True
      | solveTopes topes (TEq r PI_1) -> True
    TLeq (PSup a b) r ->
      solveRHS discrete saturated (TAnd (TLeq a r) (TLeq b r))
    TLeq l (PInf a b) ->
      solveRHS discrete saturated (TAnd (TLeq l a) (TLeq l b))
    TLeq l (PSup a b) ->
      solveRHS discrete saturated (TOr (TLeq l a) (TLeq l b))
    TLeq (PInf a b) r ->
      solveRHS discrete saturated (TOr (TLeq a r) (TLeq b r))
    TAnd l r -> solveRHS discrete saturated l && solveRHS discrete saturated r
    _ | goal `elem` topes -> True
    TInv{} -> False
    TUninv{} -> False
    TOr l r
      | solveRHS discrete saturated l || solveRHS discrete saturated r -> True
      | otherwise ->
          -- case on a lemma about the goal's points whose sides are not
          -- yet in the context
          let lems = [ lem | lem@(TOr t1 t2) <- generateTopesForPoints (allTopePoints goal)
                           , all (`notElem` topes) [t1, t2] ]
              withTope t = saturateAlternative (plainTope t : assumptions)
          in case lems of
               TOr t1 t2 : _ -> solveRHS discrete (withTope t1) goal && solveRHS discrete (withTope t2) goal
               _ -> False
    _ -> False

-- | The syntactic part of the search, on the accessible topes alone.
solveTopes :: [Tope n] -> Tope n -> Bool
solveTopes topes tope = case tope of
  _ | TBot `elem` topes -> True
  TTop -> True
  TEq (PPair x y) (PPair x' y')
    | solveTopes topes (TEq x x') && solveTopes topes (TEq y y') -> True
  TEq l@(PPair x y) r
    | KProd _ _ <- cubeOf l
    , solveTopes topes (TEq x (pointFirst r))
    , solveTopes topes (TEq y (pointSecond r)) -> True
  TEq l r@(PPair x y)
    | KProd _ _ <- cubeOf r
    , solveTopes topes (TEq (pointFirst l) x)
    , solveTopes topes (TEq (pointSecond l) y) -> True
  TEq P2_0 PI_0 -> True
  TEq PI_0 P2_0 -> True
  TEq P2_1 PI_1 -> True
  TEq PI_1 P2_1 -> True
  TEq l r -> or
    [ l == r
    , tope `elem` topes
    , TEq r l `elem` topes ]
  TLeq l r
    | l == r -> True
    | solveTopes topes (TEq l r) -> True
    | solveTopes topes (TEq l P2_0) -> True
    | solveTopes topes (TEq l PI_0) -> True
    | solveTopes topes (TEq r P2_1) -> True
    | solveTopes topes (TEq r PI_1) -> True
  TAnd l r -> solveTopes topes l && solveTopes topes r
  TOr l r -> solveTopes topes l || solveTopes topes r
  _ -> tope `elem` topes

