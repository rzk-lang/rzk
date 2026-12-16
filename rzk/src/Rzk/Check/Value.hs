{-# LANGUAGE DataKinds             #-}
{-# LANGUAGE FlexibleContexts      #-}
{-# LANGUAGE FlexibleInstances     #-}
{-# LANGUAGE GADTs                 #-}
{-# LANGUAGE LambdaCase            #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PatternSynonyms       #-}
{-# LANGUAGE RankNTypes            #-}
{-# LANGUAGE ScopedTypeVariables   #-}
{-# LANGUAGE StandaloneDeriving    #-}
{-# LANGUAGE TypeApplications      #-}
-- The 'HasHeads' instance of the signature is an orphan: the class is
-- free-foil-NBE's and the signature is "Rzk.Check.Syntax"'s, and it
-- belongs with the rules here.
{-# OPTIONS_GHC -Wno-orphans #-}
-- | Values: Rzk's rules as an 'Eval' instance of free-foil-NBE on the
-- checker's context.
--
-- Evaluation is the library's; this module gives it the elimination rules
-- (β, the projections, path induction, @let@, ι-reduction of generated data
-- eliminators, a @recOR@ whose guard the tope
-- context entails, the lattice and flip operations of the cube layer, the
-- connectives of the tope layer), the η laws of λ and pairs, what each
-- binder adds to the context, how two nodes compare (subtyping in the
-- context's variance, holes, topes by entailment), and the refinement of a
-- neutral by a restriction of its type.
--
-- The algorithm is free-foil-NBE's (Renata Shakirova and Nikolai Kudasov):
-- normalisation by evaluation generic in the signature, conversion checking
-- after Coquand (/An algorithm for type-checking dependent types/, 1996),
-- the untyped η for surjective pairs of Abel and Coquand (2007), glued
-- evaluation and approximate conversion checking after Kovács's smalltt, and
-- subtyping as conversion with the direction in the context, as in Rocq's
-- kernel and in Rzk's own unification. The rules follow the evaluator and
-- the unification of "Rzk.TypeCheck".
module Rzk.Check.Value
  ( -- * Values
    Value
  , Whnf
  , pattern VUniverse
  , pattern VUniverseCube
  , pattern VUniverseTope
  , pattern VCubeUnit
  , pattern VCubeUnitStar
  , pattern VCube2
  , pattern VCube2_0
  , pattern VCube2_1
  , pattern VCubeI
  , pattern VCubeI_0
  , pattern VCubeI_1
  , pattern VCubeProduct
  , pattern VCubeFlip
  , pattern VCubeUnflip
  , pattern VCubeSup
  , pattern VCubeInf
  , pattern VTopeTop
  , pattern VTopeBottom
  , pattern VTopeEQ
  , pattern VTopeLEQ
  , pattern VTopeAnd
  , pattern VTopeOr
  , pattern VTopeInv
  , pattern VTopeUninv
  , pattern VRecBottom
  , pattern VRecOr
  , pattern VTypeFun
  , pattern VTypeShape
  , pattern VTypeSigma
  , pattern VTypeId
  , pattern VApp
  , pattern VLet
  , pattern VLambda
  , pattern VPair
  , pattern VFirst
  , pattern VSecond
  , pattern VRefl
  , pattern VIdJ
  , pattern VMatch
  , pattern VMatchArm
  , pattern VUnit
  , pattern VTypeUnit
  , pattern VTypeAsc
  , pattern VAnn
  , pattern VTypeRestricted
  , pattern VTypeModal
  , pattern VModApp
  , pattern VModExtract
  , pattern VLetMod
  , pattern VHole
  , Env
    -- * Evaluation and readback
  , evalCore
  , evalScope
  , quoteIn
  , quoteFolded
  , quoteWhnfFolded
  , quoteWhnfCore
  , nfCore
  , force
  , conv
  , convertible
    -- * Values the rules build
  , vnode
  , universe
  , cubeUniverse
  , topeUniverse
  , vcube2
  , vcubeI
  , vtopeBottom
  , vunit
  , vtypeUnit
  , vhole
  , vrecBottom
    -- * Elimination
  , appValue
  , modalPayload
  , collectValueSpine
  , firstValueIn
  , secondValueIn
  , idJValueIn
  , firstValue
  , secondValue
  , codomainAt
  , Pi (..)
  , piOf
  , Sigma (..)
  , sigmaOf
  , Family (..)
  , familyOf
  , isTopShape
  , stripRestrictions
  , restrictionsOf
    -- * Patterns
  , patternValue
  , bindPattern
  , patternEntries
  , singlePattern
  , underPattern
  , underLetPattern
  , underFreshVar
  , isCube
  , topShapeValue
  , shapeOrTop
    -- * The tope layer
  , topeOf
  , pointOf
  , cubeOfType
  , entailsValue
  , assumeValue
  , piDomainEntails
  , topeAndValue
  , recOrType
    -- * Types of neutrals
  , Neutral
  , asNeutral
  , neutralType
    -- * Holes
  ) where

import qualified Control.Monad               as Monad
import           Control.Monad.Foil          (DExt, Distinct, NameBinder, Scope)
import qualified Control.Monad.Foil          as Foil
import           Control.Monad.Free.Foil     (AST (..), ScopedAST (..))
import           Data.Bifoldable             (bifoldMap)
import           Data.Bifunctor              (bimap)
import           Data.List                   (intercalate)
import           Data.Maybe                  (fromMaybe, listToMaybe)
import           Data.Monoid                 (Any (..))
import           Data.Void                   (Void)

import           FreeFoil.NbE                (EtaScoped (..), EtaTerm (..),
                                              Eval (..), Extend (..),
                                              GlueSpeculation (..),
                                              HasDefinitions (..),
                                              HasHeads (..))
import qualified FreeFoil.NbE                as NbE
import qualified FreeFoil.NbE.Conversion     as Conv

import           Language.Rzk.Foil.Names     (TModality (..), VarIdent)
import           Rzk.Check.Context
import           Rzk.Check.Modality         (comp)
import           Rzk.Check.Syntax
import           Rzk.Check.Topes

-- * Values

type Whnf = NbE.Whnf Pattern Sig

type Env i n = Foil.Substitution (NbE.Value Pattern Sig) i n

-- A node's constructor, for fingerprints.
deriving instance Show (Sig () ())

-- * The library's hooks

-- | A defined name is glued to its value; any other name is a neutral.
instance HasDefinitions Context Pattern Sig where
  {-# INLINE contextDefinition #-}
  contextDefinition _ ctx x = case entryValue (lookupEntry x ctx) of
    Just value -> NbE.vglued x value
    Nothing    -> NbE.vvar x
  {-# INLINE contextUnfolding #-}
  contextUnfolding _ ctx folded unfolded = case ctxUnfolding ctx of
    Folded   -> folded
    Unfolded -> unfolded
  -- As in the classic checker's spine comparison, congruence keeps a
  -- shared definition folded while comparing its arguments by conversion.
  -- Unfolding the head first can duplicate those arguments throughout its body.
  {-# INLINE contextGlueSpeculation #-}
  contextGlueSpeculation _ ctx x _ y _ = case ctxApproximation ctx of
    ApproxRigid
      | x == y    -> TryFolded ctx (Just ctx { ctxApproximation = ApproxFull })
      | otherwise -> CompareUnfolded ctx
    ApproxFlex
      | x == y    -> TryFolded ctx Nothing
      | otherwise -> Unrelated
    ApproxFull
      | x == y    -> TryFolded ctx (Just ctx)
      | otherwise -> CompareUnfolded ctx
  {-# INLINE contextUnfoldGlued #-}
  contextUnfoldGlued _ ctx _ _ = case ctxApproximation ctx of
    ApproxFlex -> Nothing
    _          -> Just ctx

-- | The heads: the function of an application, the pair of a projection,
-- the path of an induction.
instance HasHeads Sig where
  {-# INLINE headsWith #-}
  headsWith hd other = \case
    AppF md f x        -> AppF md (hd f) (other x)
    FirstF p           -> FirstF (hd p)
    SecondF p          -> SecondF (hd p)
    IdJF tA a tC d x p -> IdJF (other tA) (other a) (other tC) (other d) (other x) (hd p)
    AnnF t ty          -> AnnF (hd t) (other ty)
    node               -> bimap id other node

{-# SPECIALIZE NbE.eval ::
      (Distinct o, Distinct i) => Scope o -> Context o -> Env i o -> Core i -> Value o #-}
{-# SPECIALIZE NbE.quote :: Distinct n => Scope n -> Context n -> Value n -> Core n #-}
{-# SPECIALIZE NbE.nf :: Distinct n => Scope n -> Context n -> Core n -> Core n #-}
{-# SPECIALIZE Conv.conv :: Distinct n => Scope n -> Context n -> Value n -> Value n -> Bool #-}
{-# SPECIALIZE Conv.convertible :: Distinct n => Scope n -> Context n -> Core n -> Core n -> Bool #-}

-- | Compare each expected restriction with an actual restriction having the
-- same tope, consuming the match so that aligned lists behave like 'zipWith'.
-- Without a match, use the fallback with all actual restrictions: consumed
-- faces may still contribute to coverage. Coherence makes a matching
-- comparison sufficient on every other overlap.
compareRestrictionsWith
  :: Eq tope
  => (tope -> a -> b -> c)
  -> (tope -> a -> [(tope, b)] -> c)
  -> [(tope, a)]
  -> [(tope, b)]
  -> [c]
compareRestrictionsWith matching unmatched expected allActual = go expected allActual
  where
    go ((tope, a) : expected') remaining =
      case break ((== tope) . fst) remaining of
        (before, (_, b) : after) ->
          matching tope a b : go expected' (before ++ after)
        _ -> unmatched tope a allActual : go expected' remaining
    go [] _actual = []
{-# INLINE compareRestrictionsWith #-}

instance Eval Context Pattern Sig where
  {-# INLINABLE evalSig #-}
  evalSig scope ctx env = \case
    AppF md fun arg -> applyValue scope ctx (Just md) (ev fun) (evUnder md arg)
    PairF md a b -> NbE.vnode (PairF md (evUnder md a) (ev b))
    FirstF p -> firstValueIn scope ctx (ev p)
    SecondF p -> secondValueIn scope ctx (ev p)
    AnnF term ty -> NbE.eliminate (ev term) $ \case
      VRecOr rs -> NbE.vnode (AnnF (NbE.vnode (RecOrF rs)) (ev ty))
      VHole name -> NbE.vnode (AnnF (vhole name) (ev ty))
      other -> NbE.fromWhnf other
    LetF _mty val body -> evalScope scope ctx env body (ev val)
    LambdaF param body ->
      NbE.vsuspended env (LambdaF (fmap evalParam param) body)
    TypeShapeF md dom shape -> NbE.vnode (TypeShapeF md (evUnder md dom) (fmap ev shape))
    TypeFunF md dom shape ret ->
      NbE.vsuspended env (TypeFunF md (evUnder md dom) (fmap ev shape) ret)
    TypeSigmaF md dom ret -> NbE.vsuspended env (TypeSigmaF md (evUnder md dom) ret)
    TypeModalF md ty -> NbE.vnode (TypeModalF md (evUnder md ty))
    ModAppF md val -> modalApplication md (evUnder md val)
    ModExtractF app inn val -> extractValue app inn (evUnder app val)
    LetModF app inn ty motive val body ->
      let value = evUnder app val
      in case modalPayload app inn value of
           Just payload -> evalScope scope ctx env body payload
           Nothing -> NbE.vsuspended env (LetModF app inn (fmap ev ty) (fmap ev motive) value body)
    TypeAscF term _ty -> ev term
    IdJF tA a tC d x p -> idJValueIn scope ctx (ev tA) (ev a) (ev tC) (ev d) (ev x) (ev p)
    -- A face whose tope is ⊥ restricts nothing, and a type with no face
    -- left is its underlying type, as the old checker's weak head normal
    -- form dropped them. Such a face arises by instantiation, as with the
    -- subshape ⊥ of a shape.
    TypeRestrictedF ty rs ->
      case [ (tope', face) | (tope, face) <- rs, let tope' = ev tope, not (isBottomTope tope') ] of
        []  -> ev ty
        rs' -> NbE.vnode (TypeRestrictedF (ev ty) [ (tope', ev face) | (tope', face) <- rs' ])
    -- The branch whose guard the tope context entails; otherwise the one
    -- branch if they are all the same term; otherwise stuck.
    RecOrF rs ->
      let rs' = [ (ev guard, branch) | (guard, branch) <- rs ]
      in case [ branch | (guard, branch) <- rs', entailsValue scope ctx guard ] of
           branch : _ -> ev branch
           [] -> case map snd rs of
             branch : branches
               | all (eqCore branch) branches -> ev branch
             _ -> NbE.vnode (RecOrF [ (guard, ev branch) | (guard, branch) <- rs' ])
    -- the cube layer
    CubeFlipF t -> flipValue (ev t)
    CubeUnflipF t -> unflipValue (ev t)
    TopeInvF t -> invertTope (ev t)
    TopeUninvF t -> uninvertTope (ev t)
    CubeSupF l r -> supValue (ev l) (ev r)
    CubeInfF l r -> infValue (ev l) (ev r)
    -- the tope layer
    TopeAndF l r -> case NbE.force (ev l) of
      VTopeBottom -> vtopeBottom
      NbE.Stuck l' -> case NbE.force (ev r) of
        VTopeBottom -> vtopeBottom
        NbE.Stuck r' -> NbE.vnode (TopeAndF l' r')
    TopeOrF l r -> case (NbE.force (ev l), NbE.force (ev r)) of
      (VTopeBottom, r') -> NbE.fromWhnf r'
      (l', VTopeBottom) -> NbE.fromWhnf l'
      (l', r') -> NbE.vnode (TopeOrF (NbE.fromWhnf l') (NbE.fromWhnf r'))
    node -> NbE.evalNode scope ctx env node
    where
      ev = NbE.eval scope ctx env
      evUnder md = NbE.eval scope (lockContext md ctx) env
      evalParam (Param md dom shape) = Param md (evUnder md dom) (fmap ev shape)

  -- The observers of a λ apply the other value to the pattern; those of a
  -- pair project it.
  {-# INLINE etaMatchWith #-}
  etaMatchWith scoped term = \case
    -- the domain annotation is not compared: both sides have the same type
    LambdaF _ body -> Just (LambdaF Nothing (scoped body (EtaScoped appliedToPattern)))
    PairF md a b -> Just (PairF md (term a (EtaTerm (\_ _ -> firstValue))) (term b (EtaTerm (\_ _ -> secondValue))))
    ModAppF md payload | md /= Flat ->
      Just (ModAppF md (term payload (EtaTerm (\_ _ -> extractValue Id md))))
    _ -> Nothing

  -- What a binder adds to the context.
  {-# INLINE extendScopedWith #-}
  extendScopedWith scoped term = \case
    LambdaF mparam body ->
      LambdaF (fmap (fmap term) mparam) (scoped body (lambdaBinder mparam))
    TypeFunF md dom mshape ret ->
      TypeFunF md (term dom) (fmap term mshape) (scoped ret (piBinder md dom mshape))
    TypeSigmaF md a b ->
      TypeSigmaF md (term a) (scoped b (sigmaBinder md a))
    LetF mty val body ->
      LetF (fmap term mty) (term val) (scoped body (letBinder mty val))
    LetModF app inn mty mmotive val body ->
      LetModF app inn (fmap term mty) (fmap term mmotive) (term val)
        (scoped body (modalLetBinder app inn mty))
    MatchArmF body -> MatchArmF (scoped body opaqueBinder)
    node -> bimap (const noScopedPosition) term node
    where
      noScopedPosition = panicImpossible "a scoped position of a node without scoped positions"

  -- Two values that differ are equal all the same if they are points and
  -- the tope context entails their equation, as the old unification
  -- compared every two terms whose type is a cube; or if they are equal in
  -- every alternative of a disjunctive tope context, as the old unification
  -- retried a failed comparison in each alternative (a neutral restricted
  -- on the faces of a horn is its face's term in each of them).
  {-# INLINE relateMismatch #-}
  relateMismatch scope ctx l r = pointsEqual || equalInEveryAlternative
    where
      pointsEqual =
        isPointValue scope ctx l && isPointValue scope ctx r
          && entails (ctxTopes ctx) (TEq (pointOf scope ctx l) (pointOf scope ctx r))
      equalInEveryAlternative = case alternatives (ctxTopes ctx) of
        []   -> False
        alts -> all (\topes -> conv scope ctx { ctxTopes = topes } l r) alts

  -- Subtyping in the context's variance; the cases of the old unification
  -- that are not a structural comparison of the children.
  {-# INLINE relateWith #-}
  relateWith scope ctx scoped compareTerm compareHead l r = case (l, r) of
    -- the annotation of a neutral takes no part in the comparison
    (AnnF nL _, AnnF nR _) -> Just (term nL nR ctx)
    (AnnF nL _, _) | Just rv <- nodeValue r -> Just (term nL rv ctx)
    (_, AnnF nR _) | Just lv <- nodeValue l -> Just (term lv nR ctx)
    -- a hole stands for a term of the expected type
    (HoleF _, _) -> Just mempty
    (_, HoleF _) -> Just mempty
    -- recBOT inhabits every type, unit is the only point of Unit
    (RecBottomF, _) -> Just mempty
    (_, RecBottomF) -> Just mempty
    (UnitF, _) -> Just mempty
    (_, UnitF) -> Just mempty
    (TypeModalF md a, TypeModalF md' b)
      | md == md' -> Just (term a b (lockContext md ctx))
    (ModAppF md a, ModAppF md' b)
      | md == md' -> Just (term a b (lockContext md (withVariance Invariant ctx)))
    -- The outer lock records how the value was checked. The inner
    -- modality determines the counit, as in the classic comparison.
    (ModExtractF app inn a, ModExtractF _ inn' b)
      | inn == inn' -> Just (term a b (lockContext app (withVariance Invariant ctx)))
    (LetModF app inn ty _ a body, LetModF app' inn' _ _ b body')
      | app == app', inn == inn' -> Just $
          term a b (lockContext app (withVariance Invariant ctx))
          <> scoped body body' (withVariance Invariant ctx) (modalLetBinder app inn ty)
    (PairF md a b, PairF md' a' b')
      | md == md' -> Just $
          term a a' (lockContext md (withVariance Invariant ctx))
          <> term b b' (withVariance Invariant ctx)

    -- Two recORs are coherent branch by branch. Equal guards need only the
    -- corresponding branch comparison: coherence of both recORs supplies
    -- every other overlap. An unmatched guard keeps the full cross-product
    -- comparison. A recOR against another term agrees with it under each guard.
    (RecOrF rsL, RecOrF rsR) ->
      let rsL' = [ (topeOf scope ctx tope, (tope, branch)) | (tope, branch) <- rsL ]
          rsR' = [ (topeOf scope ctx tope, (tope, branch)) | (tope, branch) <- rsR ]
      in Just $ mconcat $ compareRestrictionsWith
        (\_ (topeL, branchL) (_, branchR) -> underOverlap topeL (term branchL branchR))
        (\_ (topeL, branchL) rsR'' -> mconcat
          [ underOverlap (topeAndValue topeL topeR) (term branchL branchR)
          | (_, (topeR, branchR)) <- rsR'' ])
        rsL' rsR'
    (RecOrF rsL, _) | Just rv <- nodeValue r -> Just $ mconcat
      [ underOverlap tL (term bL rv) | (tL, bL) <- rsL ]
    (_, RecOrF rsR) | Just lv <- nodeValue l -> Just $ mconcat
      [ underOverlap tR (term lv bR) | (tR, bR) <- rsR ]

    -- two topes are compared by entailment in the context's variance: the
    -- subtype's tope entails the supertype's
    _ | isTopeNode l, isTopeNode r, Just lv <- nodeValue l, Just rv <- nodeValue r ->
      let tl = topeOf scope ctx lv
          tr = topeOf scope ctx rv
          topes = ctxTopes ctx
      in guarded $ case ctxVariance ctx of
           Covariant     -> topesEntail topes [tr] tl
           Contravariant -> topesEntail topes [tl] tr
           Invariant     -> equivalent topes tl tr

    -- the cube 2 is a subcube of 𝕀
    (CubeIF, Cube2F) | Covariant <- ctxVariance ctx     -> Just mempty
    (Cube2F, CubeIF) | Contravariant <- ctxVariance ctx -> Just mempty

    -- refl is refl: its endpoints are those of its type
    (ReflF _, ReflF _) -> Just mempty

    -- two lambdas: their domains, and the bodies where both shapes hold,
    -- both by conversion, since a lambda is a term
    (LambdaF mpL bodyL, LambdaF mpR bodyR) -> Just $
      (case (mpL, mpR) of
         (Just pL, Just pR) -> term (paramDomain pL) (paramDomain pR) (lockContext (paramModality pL) (withVariance Invariant ctx))
         _ -> mempty)
      <> scoped bodyL bodyR (withVariance Invariant ctx) (lambdasBinder mpL mpR)

    -- a family type: the cube in the opposite variance, the shape in the
    -- context's variance (the family's subtyping is covariant in it, and
    -- the tope context plays no part)
    (TypeShapeF md cubeL mshapeL, TypeShapeF md' cubeR mshapeR)
      | md == md' ->
          let domain = term cubeL cubeR (lockContext md (withVariance (opposite (ctxVariance ctx)) ctx))
          in case (mshapeL, mshapeR) of
               (Nothing, Nothing) -> Just domain
               (Just sL, Just sR) -> Just (domain <> term sL sR ctx)
               (Nothing, Just sR) | Just top <- shapeOrTop scope ctx cubeL Nothing ->
                 Just (domain <> term top sR ctx)
               (Just sL, Nothing) | Just top <- shapeOrTop scope ctx cubeR Nothing ->
                 Just (domain <> term sL top ctx)
               _ -> Nothing

    -- As in classic unification, the supertype's Π domain entails the
    -- subtype's domain in the current face context.
    (TypeFunF md domL mshapeL retL, TypeFunF md' domR mshapeR retR)
      | md == md' ->
          let variance = ctxVariance ctx
              locked = lockContext md ctx
              domainCtx = withSubject Nothing (withVariance (opposite variance) locked)
              codomain dom = scoped retL retR ctx (pisBinder md dom mshapeL mshapeR)
          in case (mshapeL, mshapeR) of
               (Nothing, Nothing) -> Just (compareTerm domL domR domainCtx <> codomain domR)
               _ -> do
                 -- Check the cubes before applying both shapes to one point.
                 Monad.guard (conv scope domainCtx domL domR)
                 shapeL <- shapeOrTop scope locked domL mshapeL
                 shapeR <- shapeOrTop scope locked domR mshapeR
                 let dom = case variance of
                       Covariant -> domL
                       _         -> domR
                 Monad.guard $ underFreshVar scope ctx md dom Nothing $ \scope' opened name ->
                   let atPoint shape = appValue scope' opened (Foil.sink shape) (NbE.vvar name)
                   in piDomainEntails scope' opened (atPoint shapeL) (atPoint shapeR)
                 pure (compareTerm domL domR domainCtx <> codomain dom)
    (TypeSigmaF md aL bL, TypeSigmaF md' aR bR)
      | md == md' -> Just (term aL aR (lockContext md ctx) <> scoped bL bR ctx (sigmaBinder md aR))
    -- identity types: the carrier and the endpoints are terms, which agree
    -- by conversion; subtyping between endpoints that are types would let
    -- transport along a path identify any two elements
    (TypeIdF xL tAL yL, TypeIdF xR tAR yR) -> Just $
      (case (tAL, tAR) of
         (Just tL, Just tR) -> term tL tR (withVariance Invariant ctx)
         _ -> mempty)
        <> term xL xR (withVariance Invariant ctx) <> term yL yR (withVariance Invariant ctx)
    (AppF md fL xL, AppF md' fR xR)
      | md == md' -> Just (hd fL fR ctx <> term xL xR (lockContext md (withVariance Invariant ctx)))

    -- extension types: the underlying types, and the faces of the supertype
    -- covered by the faces of the subtype, agreeing where they overlap
    (TypeRestrictedF tyL rsL, TypeRestrictedF tyR rsR) -> fmap (compareTerm tyL tyR ctx <>) $
      case ctxVariance ctx of
        Covariant     -> facesCovered rsL rsR
        Contravariant -> facesCovered rsR rsL
        Invariant     -> (<>) <$> facesCovered rsL rsR <*> facesCovered rsR rsL
    -- a restricted type against an unrestricted one is left to the
    -- checker's subtyping, which has the term the faces are checked on

    _ -> NbE.relateNodes scope (withVariance Invariant ctx) scoped term hd l r
    where
      -- Recursive positions are not about the enclosing subject by default.
      -- The codomain of a Π is the exception: its binder applies the subject.
      term x y ctx' = compareTerm x y (withSubject Nothing ctx')
      hd x y ctx' = compareHead x y (withSubject Nothing ctx')

      guarded holds = if holds then Just mempty else Nothing

      -- A comparison under a tope, which holds trivially when the tope
      -- makes the context contradictory.
      underOverlap tope compare' =
        let ctx' = assumeValue scope ctx tope
        in if entailsBottom (ctxTopes ctx') then mempty else compare' ctx'

      -- The faces of the supertype are covered by the faces of the subtype:
      -- under each face of the supertype, the subtype's topes cover the
      -- context, and the boundary terms agree under each overlap. An equal
      -- tope gives coverage immediately and, by coherence, makes comparisons
      -- with the other faces unnecessary. The sides of the comparison are
      -- kept whichever side is the supertype.
      facesCovered superRs subRs =
        let superRs' = [ (topeOf scope ctx tope, (tope, term0)) | (tope, term0) <- superRs ]
            subRs' = [ (topeOf scope ctx tope, (tope, term')) | (tope, term') <- subRs ]
            sided term0 term' ctx' = case ctxVariance ctx of
              Contravariant -> term term' term0 ctx'
              _             -> term term0 term' ctx'
        in fmap mconcat $ sequence $ compareRestrictionsWith
          (\_ (tope, term0) (_, term') -> Just (underOverlap tope (sided term0 term')))
          (\_ (tope, term0) allActual ->
            let face = assumeValue scope ctx tope
            in if entailsBottom (ctxTopes face) then Just mempty
               else if entailsUnion (ctxTopes face)
                 [ topeOf scope face tope' | (_, (tope', _)) <- allActual ]
                 then Just $ mconcat
                   [ let overlap = assumeValue scope face tope'
                     in if entailsBottom (ctxTopes overlap) then mempty else sided term0 term' overlap
                   | (_, (tope', term')) <- allActual ]
                 else Nothing)
          superRs' subRs'

  -- A neutral reduces by a restriction of its type whose tope holds, and
  -- a point of the unit type is unit. A variable's type is its entry's; a
  -- neutral built by evaluation carries its type ('AnnF'), and refinement
  -- reads only the top of it, as the old checker's weak head normal form
  -- read the type of a term.
  {-# INLINE refineVar #-}
  refineVar scope ctx x = refineNeutral scope ctx (NbE.vvar x)

  {-# INLINE refineSig #-}
  refineSig scope ctx value node = case node of
    AppF{}    -> refineNeutral scope ctx value
    FirstF{}  -> refineNeutral scope ctx value
    SecondF{} -> refineNeutral scope ctx value
    IdJF{}    -> refineNeutral scope ctx value
    ModExtractF app inn val ->
      extractValue app inn (NbE.refine scope (lockContext app ctx) val)
    LetModF app inn _ _ val _
      | VLetMod env _ _ _ _ _ body <- NbE.forceFolded value
      , Just payload <- modalPayload app inn (NbE.refine scope (lockContext app ctx) val) ->
          evalScope scope ctx env body payload
    AnnF term _
      | VRecOr rs <- NbE.force term, Just b <- entailedRecOrBranch scope ctx rs -> NbE.refine scope ctx b
    AnnF{}    -> refineNeutral scope ctx value
    -- a recOR evaluated before its guard was assumed takes the branch the
    -- context now entails, as the old checker decided it in its weak head
    -- normal form (a type cached in an annotation may hold one)
    RecOrF rs | Just b <- entailedRecOrBranch scope ctx rs -> NbE.refine scope ctx b
    _         -> value

  -- A pattern stands for its names paired; bound to a value, its leaves
  -- get the projections.
  {-# INLINE binderValue #-}
  binderValue _ _ pat = Just (patternValue pat)

  {-# INLINE bindValue #-}
  bindValue _ _ env pat v = Just (bindPattern env pat v)

-- | Is a value a point of a cube: an endpoint, an operation on points, or
-- a neutral whose type is a cube? A pair of points is not asked about:
-- conversion compares its components, which are.
isPointValue :: Distinct n => Scope n -> Context n -> Value n -> Bool
isPointValue scope ctx v = case NbE.force v of
  NbE.VNode node -> case node of
    CubeUnitStarF -> True
    Cube2_0F      -> True
    Cube2_1F      -> True
    CubeI_0F      -> True
    CubeI_1F      -> True
    CubeSupF{}    -> True
    CubeInfF{}    -> True
    CubeFlipF{}   -> True
    CubeUnflipF{} -> True
    PairF{}       -> False
    AnnF _ ty -> isCube scope ctx ty
    _             -> neutralOfCube
  NbE.VVar _ -> neutralOfCube
  _ -> False
  where
    neutralOfCube = maybe False (isCube scope ctx . neutralType scope ctx) (asNeutral v)

-- | Is a tope value ⊥?
isBottomTope :: Value n -> Bool
isBottomTope v = case NbE.force v of
  VTopeBottom -> True
  _                     -> False

-- | A node without scoped positions, as a value.
nodeValue :: Sig a (Value n) -> Maybe (Value n)
nodeValue node
  | getAny (bifoldMap (const (Any True)) (const mempty) node) = Nothing
  | otherwise = Just (NbE.vnode (bimap (const noScoped) id node))
  where
    noScoped = panicImpossible "a scoped position of a node without scoped positions"

-- | Refine a neutral by its type: a restriction whose tope the context
-- entails gives its term; the unit type gives unit. The type of a neutral
-- carries the restrictions of the types of the prefixes of its spine (see
-- 'neutralType'): in @g t x@ with @g : (t : ψ) → (X → A) [ϕ t ↦ f t]@, it
-- is @g t@ that is @f t@ under @ϕ t@, so @g t x@ is @f t x@. The result,
-- like the term of a restriction, is refined in turn, since it may be a
-- neutral restricted further (a component of a pair restricted under a
-- smaller tope).
refineNeutral :: Distinct n => Scope n -> Context n -> Value n -> Value n
refineNeutral scope ctx value = fromMaybe value (refinedNeutral scope ctx value)

-- | A neutral refined by its type, or 'Nothing' if the type has no
-- restriction the context entails and is not unit.
refinedNeutral :: Distinct n => Scope n -> Context n -> Value n -> Maybe (Value n)
refinedNeutral scope ctx value = do
  neutral <- asNeutral value
  let ty = neutralType scope ctx neutral
  case NbE.force (stripRestrictions ty) of
    VTypeUnit -> Just vunit
    _ -> NbE.refine scope ctx <$>
           listToMaybe [ t | (tope, t) <- restrictionsOf ty, entailsValue scope ctx tope ]

-- | The first branch of a @recOR@ whose guard the context entails.
entailedRecOrBranch :: Distinct n => Scope n -> Context n -> [(Value n, Value n)] -> Maybe (Value n)
entailedRecOrBranch scope ctx rs = listToMaybe [ b | (guard, b) <- rs, entailsValue scope ctx guard ]

-- * Evaluation and readback

-- | A core term as a value, in the scope it was checked in.
evalCore :: Distinct n => Scope n -> Context n -> Core n -> Value n
{-# INLINE evalCore #-}
evalCore scope ctx = NbE.eval scope ctx Foil.identitySubst

-- | A scoped term at a value for its pattern.
evalScope :: (Distinct n, Distinct i) => Scope n -> Context n -> Env i n -> ScopedCore i -> Value n -> Value n
{-# INLINE evalScope #-}
evalScope scope ctx env (ScopedAST pat body) arg = case Foil.assertDistinct pat of
  Foil.Distinct -> NbE.eval scope ctx (bindPattern env pat arg) body

quoteIn :: Distinct n => Scope n -> Context n -> Value n -> Core n
{-# INLINE quoteIn #-}
quoteIn scope ctx = stripAnnotations . NbE.quote scope ctx

-- | Read a value back with defined names folded, as the checker's own terms
-- spell them.
quoteFolded :: Distinct n => Scope n -> Context n -> Value n -> Core n
quoteFolded scope ctx = stripAnnotations . NbE.quote scope ctx { ctxUnfolding = Folded }

-- | Read back the weak head normal form of a value: the head unfolded and
-- reduced, its arguments read back with defined names folded, as the old
-- checker's @#compute-whnf@ printed them.
quoteWhnfFolded :: Distinct n => Scope n -> Context n -> Value n -> Core n
quoteWhnfFolded scope ctx =
  stripAnnotations . NbE.quoteWhnf scope ctx { ctxUnfolding = Folded } . NbE.fromWhnf . NbE.force

-- | Evaluate a core term and read back its weak head normal form.
quoteWhnfCore :: Distinct n => Scope n -> Context n -> Core n -> Core n
quoteWhnfCore scope ctx = quoteWhnfFolded scope ctx . evalCore scope ctx

nfCore :: Distinct n => Scope n -> Context n -> Core n -> Core n
{-# INLINE nfCore #-}
nfCore scope ctx = stripAnnotations . NbE.nf scope ctx

force :: Value n -> Whnf n
{-# INLINE force #-}
force = NbE.force

-- | Compare an expected value with an actual one in the context's variance.
-- Restricted types against unrestricted ones use the comparison subject, if
-- there is one, to check the faces against the actual term.
conv :: Distinct n => Scope n -> Context n -> Value n -> Value n -> Bool
{-# INLINE conv #-}
conv scope ctx expected actual
  | entailsBottom (ctxTopes ctx) = True
  | otherwise = case (force expected, force actual) of
      (VTypeRestricted{}, VTypeRestricted{}) -> generic
      (_, VTypeRestricted tyA _) | Covariant <- ctxVariance ctx ->
        conv scope ctx expected tyA
      (VTypeRestricted tyE _, _) | Contravariant <- ctxVariance ctx ->
        conv scope ctx tyE actual
      (VTypeRestricted _ _, _) | Covariant <- ctxVariance ctx, Just subject <- ctxSubject ctx ->
        withTrivialRestriction subject actual
      (_, VTypeRestricted _ _) | Contravariant <- ctxVariance ctx, Just subject <- ctxSubject ctx ->
        withTrivialRestriction subject expected
      _ -> generic
  where
    generic = Conv.conv scope ctx expected actual
    withTrivialRestriction subject other =
      let subjectV = evalCore scope ctx subject
          restricted = NbE.vnode (TypeRestrictedF other [(NbE.vnode TopeTopF, subjectV)])
      in case ctxVariance ctx of
        Covariant -> conv scope ctx expected restricted
        Contravariant -> conv scope ctx restricted actual
        Invariant -> generic

convertible :: Distinct n => Scope n -> Context n -> Core n -> Core n -> Bool
{-# INLINE convertible #-}
convertible = Conv.convertible

-- * Values the rules build

vnode :: Sig Void (Value n) -> Value n
{-# INLINE vnode #-}
vnode = NbE.vnode

universe, cubeUniverse, topeUniverse, vcube2, vcubeI, vtopeBottom, vunit, vtypeUnit, vrecBottom :: Value n
universe = NbE.vnode UniverseF
cubeUniverse = NbE.vnode UniverseCubeF
topeUniverse = NbE.vnode UniverseTopeF
vcube2 = NbE.vnode Cube2F
vcubeI = NbE.vnode CubeIF
vtopeBottom = NbE.vnode TopeBottomF
vunit = NbE.vnode UnitF
vtypeUnit = NbE.vnode TypeUnitF
vrecBottom = NbE.vnode RecBottomF

vhole :: Maybe VarIdent -> Value n
vhole = NbE.vnode . HoleF

-- * Weak head normal forms

-- | A weak head normal form of each constructor: @VTypeFun@ for 'TypeFunF',
-- and so on. A node with scoped subterms is suspended under its environment,
-- which the pattern binds first.
pattern VUniverse :: Whnf n
pattern VUniverse <- NbE.VNode UniverseF
pattern VUniverseCube :: Whnf n
pattern VUniverseCube <- NbE.VNode UniverseCubeF
pattern VUniverseTope :: Whnf n
pattern VUniverseTope <- NbE.VNode UniverseTopeF
pattern VCubeUnit :: Whnf n
pattern VCubeUnit <- NbE.VNode CubeUnitF
pattern VCubeUnitStar :: Whnf n
pattern VCubeUnitStar <- NbE.VNode CubeUnitStarF
pattern VCube2 :: Whnf n
pattern VCube2 <- NbE.VNode Cube2F
pattern VCube2_0 :: Whnf n
pattern VCube2_0 <- NbE.VNode Cube2_0F
pattern VCube2_1 :: Whnf n
pattern VCube2_1 <- NbE.VNode Cube2_1F
pattern VCubeI :: Whnf n
pattern VCubeI <- NbE.VNode CubeIF
pattern VCubeI_0 :: Whnf n
pattern VCubeI_0 <- NbE.VNode CubeI_0F
pattern VCubeI_1 :: Whnf n
pattern VCubeI_1 <- NbE.VNode CubeI_1F
pattern VCubeProduct :: Value n -> Value n -> Whnf n
pattern VCubeProduct x1 x2 <- NbE.VNode (CubeProductF x1 x2)
pattern VCubeFlip :: Value n -> Whnf n
pattern VCubeFlip x1 <- NbE.VNode (CubeFlipF x1)
pattern VCubeUnflip :: Value n -> Whnf n
pattern VCubeUnflip x1 <- NbE.VNode (CubeUnflipF x1)
pattern VCubeSup :: Value n -> Value n -> Whnf n
pattern VCubeSup x1 x2 <- NbE.VNode (CubeSupF x1 x2)
pattern VCubeInf :: Value n -> Value n -> Whnf n
pattern VCubeInf x1 x2 <- NbE.VNode (CubeInfF x1 x2)
pattern VTopeTop :: Whnf n
pattern VTopeTop <- NbE.VNode TopeTopF
pattern VTopeBottom :: Whnf n
pattern VTopeBottom <- NbE.VNode TopeBottomF
pattern VTopeEQ :: Value n -> Value n -> Whnf n
pattern VTopeEQ x1 x2 <- NbE.VNode (TopeEQF x1 x2)
pattern VTopeLEQ :: Value n -> Value n -> Whnf n
pattern VTopeLEQ x1 x2 <- NbE.VNode (TopeLEQF x1 x2)
pattern VTopeAnd :: Value n -> Value n -> Whnf n
pattern VTopeAnd x1 x2 <- NbE.VNode (TopeAndF x1 x2)
pattern VTopeOr :: Value n -> Value n -> Whnf n
pattern VTopeOr x1 x2 <- NbE.VNode (TopeOrF x1 x2)
pattern VTopeInv :: Value n -> Whnf n
pattern VTopeInv x1 <- NbE.VNode (TopeInvF x1)
pattern VTopeUninv :: Value n -> Whnf n
pattern VTopeUninv x1 <- NbE.VNode (TopeUninvF x1)
pattern VRecBottom :: Whnf n
pattern VRecBottom <- NbE.VNode RecBottomF
pattern VRecOr :: [(Value n, Value n)] -> Whnf n
pattern VRecOr rs <- NbE.VNode (RecOrF rs)
pattern VTypeFun :: () => Distinct i => Env i n -> TModality -> Value n -> Maybe (Value n) -> ScopedCore i -> Whnf n
pattern VTypeFun env x1 x2 x3 x4 <- NbE.VSuspended env (TypeFunF x1 x2 x3 x4)
pattern VTypeShape :: TModality -> Value n -> Maybe (Value n) -> Whnf n
pattern VTypeShape x1 x2 x3 <- NbE.VNode (TypeShapeF x1 x2 x3)
pattern VTypeSigma :: () => Distinct i => Env i n -> TModality -> Value n -> ScopedCore i -> Whnf n
pattern VTypeSigma env x1 x2 x3 <- NbE.VSuspended env (TypeSigmaF x1 x2 x3)
pattern VTypeId :: Value n -> Maybe (Value n) -> Value n -> Whnf n
pattern VTypeId x1 x2 x3 <- NbE.VNode (TypeIdF x1 x2 x3)
pattern VApp :: Value n -> Value n -> Whnf n
pattern VApp x1 x2 <- NbE.VNode (AppF _ x1 x2)
pattern VLet :: () => Distinct i => Env i n -> Maybe (Value n) -> Value n -> ScopedCore i -> Whnf n
pattern VLet env x1 x2 x3 <- NbE.VSuspended env (LetF x1 x2 x3)
pattern VLambda :: () => Distinct i => Env i n -> Maybe (Param (Value n)) -> ScopedCore i -> Whnf n
pattern VLambda env x1 x2 <- NbE.VSuspended env (LambdaF x1 x2)
pattern VPair :: Value n -> Value n -> Whnf n
pattern VPair x1 x2 <- NbE.VNode (PairF _ x1 x2)
pattern VFirst :: Value n -> Whnf n
pattern VFirst x1 <- NbE.VNode (FirstF x1)
pattern VSecond :: Value n -> Whnf n
pattern VSecond x1 <- NbE.VNode (SecondF x1)
pattern VRefl :: Maybe (Value n, Maybe (Value n)) -> Whnf n
pattern VRefl x1 <- NbE.VNode (ReflF x1)
pattern VIdJ :: Value n -> Value n -> Value n -> Value n -> Value n -> Value n -> Whnf n
pattern VIdJ x1 x2 x3 x4 x5 x6 <- NbE.VNode (IdJF x1 x2 x3 x4 x5 x6)
pattern VMatch :: TModality -> Value n -> Maybe (Value n) -> [(VarIdent, Value n)] -> Whnf n
pattern VMatch x1 x2 x3 x4 <- NbE.VNode (MatchF x1 x2 x3 x4)
pattern VMatchArm :: () => Distinct i => Env i n -> ScopedCore i -> Whnf n
pattern VMatchArm env x1 <- NbE.VSuspended env (MatchArmF x1)
pattern VUnit :: Whnf n
pattern VUnit <- NbE.VNode UnitF
pattern VTypeUnit :: Whnf n
pattern VTypeUnit <- NbE.VNode TypeUnitF
pattern VTypeAsc :: Value n -> Value n -> Whnf n
pattern VTypeAsc x1 x2 <- NbE.VNode (TypeAscF x1 x2)
pattern VAnn :: Value n -> Value n -> Whnf n
pattern VAnn x1 x2 <- NbE.VNode (AnnF x1 x2)
pattern VTypeRestricted :: Value n -> [(Value n, Value n)] -> Whnf n
pattern VTypeRestricted x1 x2 <- NbE.VNode (TypeRestrictedF x1 x2)
pattern VTypeModal :: TModality -> Value n -> Whnf n
pattern VTypeModal x1 x2 <- NbE.VNode (TypeModalF x1 x2)
pattern VModApp :: TModality -> Value n -> Whnf n
pattern VModApp x1 x2 <- NbE.VNode (ModAppF x1 x2)
pattern VModExtract :: TModality -> TModality -> Value n -> Whnf n
pattern VModExtract x1 x2 x3 <- NbE.VNode (ModExtractF x1 x2 x3)
pattern VLetMod :: () => Distinct i => Env i n -> TModality -> TModality -> Maybe (Value n) -> Maybe (Value n) -> Value n -> ScopedCore i -> Whnf n
pattern VLetMod env x1 x2 x3 x4 x5 x6 <- NbE.VSuspended env (LetModF x1 x2 x3 x4 x5 x6)
pattern VHole :: Maybe VarIdent -> Whnf n
pattern VHole x1 <- NbE.VNode (HoleF x1)

-- * Modal values

modalApplication :: TModality -> Value n -> Value n
modalApplication md value = case force value of
  VModExtract _ inn original | inn == md -> original
  _ -> vnode (ModAppF md value)

extractValue :: TModality -> TModality -> Value n -> Value n
extractValue app inn value = case force value of
  VModApp md payload | md == inn -> payload
  _ -> vnode (ModExtractF app inn value)

-- | Modal introductions compute under every modality. The right adjoints
-- also allow extracting a neutral value.
modalPayload :: TModality -> TModality -> Value n -> Maybe (Value n)
modalPayload app inn value = case force value of
  VModApp md payload | md == inn -> Just payload
  _ | inn /= Flat -> Just (extractValue app inn value)
    | otherwise -> Nothing

flipValue :: Value n -> Value n
flipValue value = case force value of
  VCubeUnflip t -> t
  VCube2_0 -> modalApplication Op (vnode Cube2_1F)
  VCube2_1 -> modalApplication Op (vnode Cube2_0F)
  VCubeI_0 -> modalApplication Op (vnode CubeI_1F)
  VCubeI_1 -> modalApplication Op (vnode CubeI_0F)
  NbE.Stuck t -> vnode (CubeFlipF t)

unflipValue :: Value n -> Value n
unflipValue value = case force value of
  VCubeFlip t -> t
  VModApp Op p | VCube2_0 <- force p -> vnode Cube2_1F
  VModApp Op p | VCube2_1 <- force p -> vnode Cube2_0F
  VModApp Op p | VCubeI_0 <- force p -> vnode CubeI_1F
  VModApp Op p | VCubeI_1 <- force p -> vnode CubeI_0F
  NbE.Stuck t -> vnode (CubeUnflipF t)

invertTope :: Value n -> Value n
invertTope tope = case force tope of
  VTopeUninv t -> t
  VTopeTop -> underOp (vnode TopeTopF)
  VTopeBottom -> underOp vtopeBottom
  VTopeLEQ x y -> reflect TopeLEQF x y
  VTopeEQ x y -> reflect TopeEQF x y
  VTopeAnd l r -> distribute TopeAndF l r
  VTopeOr l r -> distribute TopeOrF l r
  _ -> vnode (TopeInvF tope)
  where
    underOp = modalApplication Op
    extract = extractValue Id Op
    reflect mk x y = underOp (vnode (mk (extract (flipValue y)) (extract (flipValue x))))
    distribute mk l r = underOp (vnode (mk (extract (invertTope l)) (extract (invertTope r))))

uninvertTope :: Value n -> Value n
uninvertTope tope = case force tope of
  VTopeInv t -> t
  VModApp Op t -> go t
  _ -> vnode (TopeUninvF tope)
  where
    go t = case force t of
      VTopeTop -> t
      VTopeBottom -> t
      VTopeAnd l r -> topeAndValue (go l) (go r)
      VTopeOr l r -> vnode (TopeOrF (go l) (go r))
      VTopeLEQ x y -> reflect TopeLEQF x y
      VTopeEQ x y -> reflect TopeEQF x y
      _ -> vnode (TopeUninvF (modalApplication Op t))
    reflect mk x y =
      vnode (mk (unflipValue (modalApplication Op y)) (unflipValue (modalApplication Op x)))

-- * Elimination

-- | Apply a function value: a λ enters its body under the pattern bound to
-- the argument; a neutral stays stuck, with the shape of a tope family it
-- is an application of as a side condition.
appValue :: Distinct n => Scope n -> Context n -> Value n -> Value n -> Value n
{-# INLINE appValue #-}
appValue scope ctx = applyValue scope ctx Nothing

applyValue :: Distinct n => Scope n -> Context n -> Maybe TModality -> Value n -> Value n -> Value n
applyValue scope ctx modality fun arg = NbE.eliminate fun $ \case
  VLambda env _ body -> evalScope scope ctx env body arg
  VRecBottom -> vrecBottom
  NbE.Stuck fun' -> case tryDataElimStep scope ctx fun' arg of
    Just stepped -> stepped
    Nothing ->
      let funType = neutralType scope ctx <$> asNeutral fun'
          family = funType >>= familyOf
          inferredModality = case family of
            Just (Family md _ _) -> md
            Nothing -> case funType >>= piOf of
              Just (Pi _ md _ _ _) -> md
              Nothing              -> Id
          stuck = NbE.vnode (AppF (fromMaybe inferredModality modality) fun' arg)
      in case family of
           Just (Family _ _ (Just shape)) | not (isTopShape shape) ->
             topeAndValue (appValue scope ctx shape arg) stuck
           _ -> annotated scope ctx stuck

-- | The head and arguments of a value application spine, in application order.
-- Annotations take no part in the spine; glued definitions unfold as needed.
collectValueSpine :: Value n -> (Value n, [Value n])
collectValueSpine = go []
  where
    go args value = case NbE.force value of
      VAnn term _ -> go args term
      VApp fun arg -> go (arg : args) fun
      _ -> (value, args)

-- | Fire the ι-rule when a generated eliminator receives a fully applied
-- point constructor as its scrutinee. Recursive fields receive an induction
-- hypothesis immediately after the field, as in the generated method types.
tryDataElimStep
  :: Distinct n
  => Scope n -> Context n -> Value n -> Value n -> Maybe (Value n)
tryDataElimStep scope ctx fun arg =
  let (headValue, headArgs) = collectValueSpine fun
      args = headArgs <> [arg]
   in case NbE.force headValue of
    NbE.VVar elimName -> case entryDataRole (lookupEntry elimName ctx) of
      Just (DataRole dataType numParams (DataElimKind md numMethods numIndices _kind))
        | (prefix, rest) <- splitAt (numParams + 1 + numMethods) args
        , (_indices, scrutinee : after) <- splitAt numIndices rest ->
            let locked = lockContext md ctx
                (conHead, conArgs) = collectValueSpine (NbE.refine scope locked scrutinee)
             in case NbE.force conHead of
              NbE.VVar conName -> case entryDataRole (lookupEntry conName ctx) of
                Just (DataRole conDataType conNumParams (DataConKind PointCon conIndex conNumFields recPositions))
                  | conDataType == dataType
                  , length conArgs == conNumParams + conNumFields ->
                      let method = prefix !! (numParams + 1 + conIndex)
                          fields = drop conNumParams conArgs
                          applyAll = foldl (appValue scope ctx)
                          prefixArgs = prefix
                          methodArgs = concat
                            [ if j `notElem` recPositions
                                then [field]
                                else case NbE.force field of
                                  VRecBottom -> [field, vrecBottom]
                                  _ -> case fieldIndices field of
                                    Just fieldIxs ->
                                      [ field
                                      , applyAll (NbE.vvar elimName)
                                          (prefixArgs <> fieldIxs <> [field]) ]
                                    Nothing -> panicImpossible
                                      "a recursive constructor field has no datatype annotation"
                            | (j, field) <- zip [0 ..] fields
                            , let fieldIndices value
                                    | numIndices == 0 = Just []
                                    | otherwise = do
                                        neutral <- asNeutral value
                                        let (typeHead, typeArgs) =
                                              collectValueSpine (neutralType scope ctx neutral)
                                        case NbE.force typeHead of
                                          NbE.VVar d | d == dataType ->
                                            Just (drop conNumParams typeArgs)
                                          _ -> Nothing
                            ]
                       in Just (applyAll method (methodArgs <> after))
                _ -> Nothing
              _ -> Nothing
      _ -> Nothing
    _ -> Nothing

firstValue :: Value n -> Value n
{-# INLINE firstValue #-}
firstValue p = NbE.eliminate p $ \case
  VPair a _ -> a
  NbE.Stuck p' -> NbE.vnode (FirstF p')

secondValue :: Value n -> Value n
{-# INLINE secondValue #-}
secondValue p = NbE.eliminate p $ \case
  VPair _ b -> b
  NbE.Stuck p' -> NbE.vnode (SecondF p')

-- | A projection, a neutral annotated with its type.
firstValueIn :: Distinct n => Scope n -> Context n -> Value n -> Value n
{-# INLINE firstValueIn #-}
firstValueIn scope ctx p = NbE.eliminate p $ \case
  VPair a _ -> a
  VRecBottom -> vrecBottom
  NbE.Stuck p' -> annotated scope ctx (NbE.vnode (FirstF p'))

secondValueIn :: Distinct n => Scope n -> Context n -> Value n -> Value n
{-# INLINE secondValueIn #-}
secondValueIn scope ctx p = NbE.eliminate p $ \case
  VPair _ b -> b
  VRecBottom -> vrecBottom
  NbE.Stuck p' -> annotated scope ctx (NbE.vnode (SecondF p'))

-- | Path induction, a neutral annotated with its type.
idJValueIn :: Distinct n => Scope n -> Context n -> Value n -> Value n -> Value n -> Value n -> Value n -> Value n -> Value n
{-# INLINE idJValueIn #-}
idJValueIn scope ctx tA a tC d x p = NbE.eliminate p $ \case
  VRefl _ -> d
  VRecBottom -> vrecBottom
  NbE.Stuck p' -> annotated scope ctx (NbE.vnode (IdJF tA a tC d x p'))

-- | A neutral with its type, computed lazily and once, from the type of
-- the neutral it eliminates (which is read off that neutral's annotation).
-- Other stuck values need no type annotation.
annotated :: Distinct n => Scope n -> Context n -> Value n -> Value n
{-# INLINE annotated #-}
annotated scope ctx v = case asNeutral v of
  Just neutral -> NbE.vnode (AnnF v (neutralType scope ctx neutral))
  Nothing -> v

-- | Is a value headed by a neutral? Canonical values can be stuck under an
-- elimination during conversion without being neutrals themselves.
isNeutralValue :: Value n -> Bool
isNeutralValue v = case NbE.forceFolded v of
  NbE.VVar _ -> True
  -- Evaluation annotates only neutrals. Conversion also compares the
  -- bare recOR under an annotation, where its type is no longer available.
  VAnn _ _ -> True
  VApp f _ -> isNeutralValue f
  VFirst p -> isNeutralValue p
  VSecond p -> isNeutralValue p
  VIdJ _ _ _ _ _ p -> isNeutralValue p
  _ -> False

-- | A value known to be a semantic neutral. The constructor is internal;
-- 'asNeutral' establishes the invariant for arbitrary values.
newtype Neutral n = Neutral (Value n)

-- | View a value as a semantic neutral when it has a neutral head.
asNeutral :: Value n -> Maybe (Neutral n)
asNeutral v
  | isNeutralValue v = Just (Neutral v)
  | otherwise = Nothing

-- | The join of two points, normalised at the endpoints.
supValue :: Value n -> Value n -> Value n
supValue l r = case (NbE.force l, NbE.force r) of
  (VCube2_0, _) -> r
  (_, VCube2_0) -> l
  (VCube2_1, _) -> l
  (_, VCube2_1) -> r
  (VCubeI_0, _) -> r
  (_, VCubeI_0) -> l
  (VCubeI_1, _) -> l
  (_, VCubeI_1) -> r
  _ -> NbE.vnode (CubeSupF l r)

-- | The meet of two points, normalised at the endpoints and distributed
-- over a join.
infValue :: Value n -> Value n -> Value n
infValue l r = case (NbE.force l, NbE.force r) of
  (VCube2_0, _) -> l
  (_, VCube2_0) -> r
  (VCube2_1, _) -> r
  (_, VCube2_1) -> l
  (VCubeI_0, _) -> l
  (_, VCubeI_0) -> r
  (VCubeI_1, _) -> r
  (_, VCubeI_1) -> l
  ((VCubeSup a b), _) -> supValue (infValue a r) (infValue b r)
  (_, (VCubeSup a b)) -> supValue (infValue l a) (infValue l b)
  _ -> NbE.vnode (CubeInfF l r)

-- | The codomain of a scope at a value for its pattern.
codomainAt :: (Distinct n, Distinct i) => Scope n -> Context n -> Env i n -> ScopedCore i -> Value n -> Value n
{-# INLINE codomainAt #-}
codomainAt = evalScope

-- | A Π type value, opened: the environment its codomain is suspended
-- under, its modality, its domain, its shape and its codomain.
data Pi n where
  Pi :: Distinct i => Env i n -> TModality -> Value n -> Maybe (Value n) -> ScopedCore i -> Pi n

piOf :: Value n -> Maybe (Pi n)
piOf v = case NbE.force (stripRestrictions v) of
  VTypeFun env md dom mshape ret -> Just (Pi env md dom mshape ret)
  _ -> Nothing

-- | The type of a tope family: its modality, its cube and its shape.
data Family n = Family TModality (Value n) (Maybe (Value n))

familyOf :: Value n -> Maybe (Family n)
familyOf v = case NbE.force (stripRestrictions v) of
  VTypeShape md cube mshape -> Just (Family md cube mshape)
  _ -> Nothing

-- | Is a shape the one that is ⊤ everywhere?
isTopShape :: Value n -> Bool
isTopShape v = case NbE.force v of
  VLambda _ _ (ScopedAST _ TopeTop) -> True
  _ -> False

-- | A Σ type value, opened.
data Sigma n where
  Sigma :: Distinct i => Env i n -> TModality -> Value n -> ScopedCore i -> Sigma n

sigmaOf :: Value n -> Maybe (Sigma n)
sigmaOf v = case NbE.force (stripRestrictions v) of
  VTypeSigma env md a b -> Just (Sigma env md a b)
  _ -> Nothing

-- | A type value with its restrictions peeled off.
stripRestrictions :: Value n -> Value n
stripRestrictions v = case NbE.force v of
  VTypeRestricted ty _ -> stripRestrictions ty
  _                                -> v

-- | The restrictions of a type value, outermost first.
restrictionsOf :: Value n -> [(Value n, Value n)]
restrictionsOf v = case NbE.force v of
  VTypeRestricted ty rs -> rs <> restrictionsOf ty
  _                                 -> []

-- * Patterns

-- | A pattern as a value of its own scope: its names, paired.
patternValue :: (Distinct n, Distinct l) => Pattern n l -> Value l
patternValue = \case
  PatternVar _ b    -> NbE.vvar (Foil.nameOf b)
  PatternWildcard b -> NbE.vvar (Foil.nameOf b)
  PatternUnit       -> vunit
  PatternPair l r -> case (Foil.assertDistinct l, Foil.assertExt r) of
    (Foil.Distinct, Foil.Ext) ->
      NbE.vnode (PairF Id (Foil.sink (patternValue l)) (patternValue r))

-- | An environment extended with a pattern bound to a value: each leaf
-- gets the projection of the value at its position, computed when the
-- name is looked up.
bindPattern :: Env i n -> Pattern i l -> Value n -> Env l n
bindPattern env pat v = case pat of
  PatternVar _ b    -> Foil.addSubst env b v
  PatternWildcard b -> Foil.addSubst env b v
  PatternUnit       -> env
  PatternPair l r   -> bindPattern (bindPattern env l (firstValue v)) r (secondValue v)

-- | The pattern binding one name.
singlePattern :: NameBinder n l -> Pattern n l
singlePattern = PatternVar Nothing

-- | The entries of a pattern's names, in binding order, from the type of
-- the value it is bound to: a pair pattern destructures a Σ type or a cube
-- product. Invalid pair patterns are rejected before semantic entry.
--
-- The context is the full context under the pattern. Callers construct it
-- with the lazy entry list being built, keeping its entry map total. The
-- entry list's spine depends only on the pattern, so constructing that map
-- does not force any entry's type.
patternEntries
  :: forall n l. (Distinct n, Distinct l)
  => Scope l -> Context l -> TModality -> Maybe LocationInfo -> Value l -> Pattern n l -> [Entry l]
patternEntries scope ctx md loc ty = patternEntriesWith scope ctx md loc ty Nothing

patternEntriesWith
  :: forall n l. (Distinct n, Distinct l)
  => Scope l -> Context l -> TModality -> Maybe LocationInfo -> Value l -> Maybe (Value l)
  -> Pattern n l -> [Entry l]
patternEntriesWith scope ctx md loc ty val pat = [ entryAt ty val pat path | path <- patternPaths pat ]
  where
    entryAt :: (Distinct x, DExt y l) => Value l -> Maybe (Value l) -> Pattern x y -> PatternPath -> Entry l
    entryAt ty' val' pat' path = case pat' of
      PatternVar x _    -> entryOf x ty' val'
      PatternWildcard _ -> entryOf Nothing ty' val'
      PatternUnit       -> panicImpossible "a path into a unit pattern"
      PatternPair l r -> case Foil.assertDistinct l of
        Foil.Distinct -> case Foil.assertExt r of
          Foil.Ext -> case NbE.force (stripRestrictions ty') of
            VTypeSigma env _ a b -> case path of
              PathLeft p  -> entryAt (inherit firstValue a) (firstValue <$> val') l p
              PathRight p ->
                let left = maybe (patternValueIn l) firstValue val'
                    rightTy = evalScope scope ctx env b left
                in entryAt (inherit secondValue rightTy) (secondValue <$> val') r p
              PathHere    -> panicImpossible "a pair pattern path at its root"
            VCubeProduct a b -> case path of
              PathLeft p  -> entryAt (inherit firstValue a) (firstValue <$> val') l p
              PathRight p -> entryAt (inherit secondValue b) (secondValue <$> val') r p
              PathHere    -> panicImpossible "a pair pattern path at its root"
            _ -> panicImpossible "a pair pattern at a non-pair type"
      where
        -- A component of a restricted pair is restricted to the same
        -- component of each boundary pair.
        inherit project component = case restrictionsOf ty' of
          [] -> component
          rs -> NbE.vnode (TypeRestrictedF component [ (tope, project face) | (tope, face) <- rs ])
    -- The names of a subpattern also belong to the whole pattern's scope.
    -- The right subpattern supplies the extension evidence for sinking.
    patternValueIn :: (Distinct x, DExt y l, Distinct y) => Pattern x y -> Value l
    patternValueIn = Foil.sink . patternValue
    entryOf mname t v = (localEntry md mname loc t) { entryValue = v }

data PatternPath = PathHere | PathLeft PatternPath | PathRight PatternPath

patternPaths :: Pattern n l -> [PatternPath]
patternPaths = \case
  PatternVar _ _    -> [PathHere]
  PatternWildcard _ -> [PathHere]
  PatternUnit       -> []
  PatternPair l r   -> map PathLeft (patternPaths l) <> map PathRight (patternPaths r)

-- * Binders

-- | The context under a pattern bound at a type, with a shape assumed for
-- it.
underPattern
  :: (Distinct n, DExt n l)
  => Scope l -> Context n -> TModality -> Value n -> Maybe (Value n) -> Pattern n l -> Context l
underPattern scope' ctx md ty mshape pat =
  let entries = patternEntries scope' ctx' md (ctxLocation ctx) (Foil.sink ty) pat
      ctx' = enterPattern pat entries ctx
  in assumeShapeAt scope' pat mshape (withFlatEndpoints scope' ctx' md pat)

-- | Enter a pattern bound to a value, including any discreteness axioms.
underLetPattern
  :: (Distinct n, DExt n l)
  => Scope l -> Context n -> TModality -> Value n -> Value n -> Pattern n l -> Context l
underLetPattern scope' ctx md ty val pat =
  let entries = patternEntriesWith scope' ctx' md (ctxLocation ctx) (Foil.sink ty) (Just (Foil.sink val)) pat
      ctx' = enterPattern pat entries ctx
  in withFlatEndpoints scope' ctx' md pat

withFlatEndpoints :: (Distinct n, Distinct l) => Scope l -> Context l -> TModality -> Pattern n l -> Context l
withFlatEndpoints scope ctx Flat pat =
  ctx { ctxTopes = foldr (addEndpoints . snd) (ctxTopes ctx) (patternNames pat) }
  where
    addEndpoints x topes =
      let entry = lookupEntry x ctx
          point = pointOf scope ctx (fromMaybe (NbE.vvar x) (entryValue entry))
          endpoints zero one = assumeDiscrete (TOr (TEq point zero) (TEq point one)) topes
      in case cubeOfType (entryType entry) of
           K2 -> endpoints P2_0 P2_1
           KI -> endpoints PI_0 PI_1
           _  -> topes
withFlatEndpoints _ ctx _ _ = ctx

-- | A context with a binder's shape assumed at the pattern bound by it.
assumeShapeAt
  :: (Distinct n, DExt n l)
  => Scope l -> Pattern n l -> Maybe (Value n) -> Context l -> Context l
assumeShapeAt scope' pat mshape ctx = case mshape of
  Nothing    -> ctx
  Just shape -> assumeValue scope' ctx (appValue scope' ctx (Foil.sink shape) (patternValue pat))

-- | The context under one fresh name of a type: the scope, the context
-- with the name's entry, and the name.
underFreshVar
  :: Distinct n
  => Scope n -> Context n -> TModality -> Value n -> Maybe (Value n)
  -> (forall l. (DExt n l, Distinct l) => Scope l -> Context l -> Foil.Name l -> r) -> r
underFreshVar scope ctx md ty mshape k = Foil.withFresh scope $ \b ->
  let pat = singlePattern b
      scope' = Foil.extendScopePattern pat scope
  in k scope' (underPattern scope' ctx md ty mshape pat) (Foil.nameOf b)

-- | Does a value stand for a cube: by its head, or by the sort of the
-- entry at its head?
isCube :: Distinct n => Scope n -> Context n -> Value n -> Bool
isCube scope ctx v = cubeOfType v /= KOther || case force v of
  VTypeModal md inner -> isCube scope (lockContext md ctx) inner
  _ -> case asNeutral v of
    Just neutral | VUniverseCube <- NbE.force (stripRestrictions (neutralType scope ctx neutral)) -> True
    _ -> False

-- | The shape of a binder over a cube with no restriction: the family
-- that is ⊤ everywhere.
topShapeValue :: Distinct n => Scope n -> Value n -> Value n
topShapeValue scope cube = Foil.withFresh scope $ \b ->
  NbE.vsuspended Foil.identitySubst
    (LambdaF (Just (Param Id cube Nothing)) (ScopedAST (singlePattern b) TopeTop))

-- | Fill in ⊤ for a missing shape when the domain is a cube. Ordinary term
-- domains keep their missing shape.
shapeOrTop :: Distinct n => Scope n -> Context n -> Value n -> Maybe (Value n) -> Maybe (Value n)
shapeOrTop scope ctx dom = \case
  Nothing | isCube scope ctx dom -> Just (topShapeValue scope dom)
  shape -> shape

-- | Apply a comparison subject to a binder's pattern, producing the subject
-- of the codomain comparison.
applySubjectToPattern
  :: (Distinct n, DExt n l)
  => TModality -> Scope l -> Pattern n l -> Context n -> Context l -> Maybe (Core l)
applySubjectToPattern md scope' pat outer inner =
  (\subject -> AppAt md (Foil.sink subject) (quoteIn scope' inner (patternValue pat))) <$> ctxSubject outer

-- | The binder of a λ, from its parameter: its domain and modality, and its
-- shape, assumed for the body. Elaborated λs always have a parameter.
lambdaBinder :: Maybe (Param (Value n)) -> Extend Context Pattern Sig n
{-# INLINE lambdaBinder #-}
lambdaBinder mparam = Extend $ \_ pat scope' ctx -> case mparam of
  Just (Param md dom mshape) -> withSubject Nothing (underPattern scope' ctx md dom mshape pat)
  Nothing -> panicImpossible "an elaborated lambda without its parameter type"

-- | The binder of a Π: its domain, and its shape assumed for the codomain.
piBinder :: TModality -> Value n -> Maybe (Value n) -> Extend Context Pattern Sig n
{-# INLINE piBinder #-}
piBinder md dom mshape = Extend $ \_ pat scope' ctx ->
  let ctx' = underPattern scope' ctx md dom mshape pat
  in withSubject (applySubjectToPattern md scope' pat ctx ctx') ctx'

sigmaBinder :: TModality -> Value n -> Extend Context Pattern Sig n
{-# INLINE sigmaBinder #-}
sigmaBinder md a = Extend $ \_ pat scope' ctx -> withSubject Nothing (underPattern scope' ctx md a Nothing pat)

-- | The binder of a let: its names have the components of the value.
letBinder :: Maybe (Value n) -> Value n -> Extend Context Pattern Sig n
{-# INLINE letBinder #-}
letBinder mty val = Extend $ \_ pat scope' ctx ->
  let ty = maybe (panicImpossible "an elaborated let without its value type") id mty
  in withSubject Nothing (underLetPattern scope' ctx Id ty val pat)

modalLetBinder :: TModality -> TModality -> Maybe (Value n) -> Extend Context Pattern Sig n
modalLetBinder app inn mty =
  sigmaBinder (comp app inn) (fromMaybe (panicImpossible "an elaborated let mod without its payload type") mty)

-- | An unsupported construct has no typed semantic binder. Entering one is
-- an invariant violation, not a reason to manufacture a hole.
opaqueBinder :: Extend Context Pattern Sig n
{-# INLINE opaqueBinder #-}
opaqueBinder = Extend $ \_ _ _ _ -> panicImpossible "an opaque semantic binder used during checking"

-- | The binder the codomains of two Π types are compared under: the right
-- one's domain, and both shapes. The codomains need to agree only where
-- the supertype's shape holds, and the comparison of the shapes, part of
-- the same comparison, makes that the conjunction of both.
pisBinder :: TModality -> Value n -> Maybe (Value n) -> Maybe (Value n) -> Extend Context Pattern Sig n
{-# INLINE pisBinder #-}
pisBinder md dom mshapeL mshapeR = Extend $ \_ pat scope' ctx ->
  let ctx' = underPattern scope' ctx md dom Nothing pat
      ctx'' = assumeShapeAt scope' pat mshapeR (assumeShapeAt scope' pat mshapeL ctx')
  in withSubject (applySubjectToPattern md scope' pat ctx ctx') ctx''

-- | The binder two lambdas are compared under: the right one's domain, and
-- both shapes, since the bodies agree only where both are defined.
lambdasBinder :: Maybe (Param (Value n)) -> Maybe (Param (Value n)) -> Extend Context Pattern Sig n
{-# INLINE lambdasBinder #-}
lambdasBinder mpL mpR = Extend $ \_ pat scope' ctx ->
  let (md, dom) = case (mpR, mpL) of
        (Just p, _) -> (paramModality p, paramDomain p)
        (_, Just p) -> (paramModality p, paramDomain p)
        _           -> panicImpossible "two elaborated lambdas without parameter types"
      ctx' = underPattern scope' ctx md dom Nothing pat
  in withSubject Nothing (assumeShapeAt scope' pat (mpR >>= paramShape) (assumeShapeAt scope' pat (mpL >>= paramShape) ctx'))

-- | The observer of a λ's body: the other value applied to the pattern.
appliedToPattern :: (Distinct n, Distinct l) => Scope l -> Context l -> Pattern n l -> Value l -> Value l
{-# INLINE appliedToPattern #-}
appliedToPattern scope ctx pat other = appValue scope ctx other (patternValue pat)

-- * The tope layer

-- | Assume a tope value.
assumeValue :: Distinct n => Scope n -> Context n -> Value n -> Context n
assumeValue scope ctx tope = ctx { ctxTopes = assume (topeOf scope ctx tope) (ctxTopes ctx) }

-- | Does the context entail a tope value?
entailsValue :: Distinct n => Scope n -> Context n -> Value n -> Bool
entailsValue scope ctx tope = entails (ctxTopes ctx) (topeOf scope ctx tope)

-- | Compare Π domain faces at a common point under the ambient assumptions.
-- The arguments are the expected and actual face, in that order.
piDomainEntails :: Distinct n => Scope n -> Context n -> Value n -> Value n -> Bool
piDomainEntails scope ctx faceE faceA =
  expected == actual || entailsInVariance || conv scope equality faceE faceA
  where
    expected = topeOf scope ctx faceE
    actual = topeOf scope ctx faceA
    topes = ctxTopes ctx
    implies antecedent consequent = entails (assume antecedent topes) consequent
    entailsInVariance = case ctxVariance ctx of
      Covariant     -> implies expected actual
      Contravariant -> implies actual expected
      Invariant     -> implies expected actual && implies actual expected
    -- Opaque tope families can agree by congruence of their arguments.
    equality = withSubject Nothing (withVariance Invariant ctx)

-- | The type of a @recOR@, as a @recOR@ of its branch types. Select a branch
-- whose guard the context entails, or the common type if all are convertible.
-- Otherwise the stuck @recOR@ of types is annotated with its type, @U@.
recOrType :: Distinct n => Scope n -> Context n -> [(Value n, Value n)] -> Value n
recOrType scope ctx rs =
  case [ b | (guard, b) <- rs, entailsValue scope ctx guard ] of
    b : _ -> b
    [] -> case rs of
      (_, b) : rest | all (conv scope (withSubject Nothing (withVariance Invariant ctx)) b . snd) rest -> b
      _ -> NbE.vnode (AnnF (NbE.vnode (RecOrF rs)) universe)

-- | The conjunction of two tope values, with ⊥ absorbing.
topeAndValue :: Value n -> Value n -> Value n
topeAndValue l r = case (NbE.force l, NbE.force r) of
  (VTopeBottom, _) -> vtopeBottom
  (_, VTopeBottom) -> vtopeBottom
  (VTopeTop, _) -> r
  (_, VTopeTop) -> l
  _ -> NbE.vnode (TopeAndF l r)

isTopeNode :: Sig a b -> Bool
isTopeNode = \case
  TopeTopF     -> True
  TopeBottomF  -> True
  TopeEQF{}    -> True
  TopeLEQF{}   -> True
  TopeAndF{}   -> True
  TopeOrF{}    -> True
  TopeInvF{}   -> True
  TopeUninvF{} -> True
  _            -> False

-- | A tope value read into the solver's syntax.
topeOf :: Distinct n => Scope n -> Context n -> Value n -> Tope n
topeOf scope ctx v = case NbE.force v of
  VTopeTop -> TTop
  VTopeBottom -> TBot
  VTopeEQ x y -> TEq (pointOf scope ctx x) (pointOf scope ctx y)
  VTopeLEQ x y -> TLeq (pointOf scope ctx x) (pointOf scope ctx y)
  VTopeAnd l r -> TAnd (topeOf scope ctx l) (topeOf scope ctx r)
  VTopeOr l r -> TOr (topeOf scope ctx l) (topeOf scope ctx r)
  VTopeInv t -> TInv (topeOf scope ctx t)
  VTopeUninv t -> TUninv (topeOf scope ctx t)
  VTypeModal md t -> TModal md (topeOf scope ctx t)
  VModApp md t -> TModApp md (topeOf scope ctx t)
  VModExtract app inn t -> TExtract app inn (topeOf scope ctx t)
  VAnn term _ -> topeOf scope ctx term
  VHole m -> THole m
  _ -> TNeutral (pointOf scope ctx v)

-- | A point value read into the solver's syntax. A variable carries its
-- cube; a defined point is unfolded.
pointOf :: Distinct n => Scope n -> Context n -> Value n -> Point n
pointOf scope ctx v = case NbE.force v of
  NbE.VVar x -> PVar x (cubeOfType (entryType (lookupEntry x ctx)))
  VAnn n _ -> pointOf scope ctx n
  VCubeUnitStar -> PStar
  VCube2_0 -> P2_0
  VCube2_1 -> P2_1
  VCubeI_0 -> PI_0
  VCubeI_1 -> PI_1
  VPair a b -> PPair (pointOf scope ctx a) (pointOf scope ctx b)
  VFirst p -> PFst (pointOf scope ctx p)
  VSecond p -> PSnd (pointOf scope ctx p)
  VCubeSup l r -> PSup (pointOf scope ctx l) (pointOf scope ctx r)
  VCubeInf l r -> PInf (pointOf scope ctx l) (pointOf scope ctx r)
  VCubeFlip p -> PFlip (pointOf scope ctx p)
  VCubeUnflip p -> PUnflip (pointOf scope ctx p)
  VModApp md p -> PModApp md (pointOf scope ctx p)
  VModExtract app inn p -> PModExtract app inn (pointOf scope ctx p)
  VHole m -> PHole m
  VApp f a ->
    PApp (maybe KOther cubeOfType (neutralType scope ctx <$> asNeutral v)) (pointOf scope ctx f) (pointOf scope ctx a)
  _ -> POpaque (fingerprint (quoteIn scope ctx v))

-- | A cube value, as far as the solver tells cubes apart.
cubeOfType :: Value n -> Cube
cubeOfType v = case NbE.force (stripRestrictions v) of
  VCubeUnit -> KUnit
  VCube2 -> K2
  VCubeI -> KI
  VCubeProduct a b -> KProd (cubeOfType a) (cubeOfType b)
  _ -> KOther

-- | A term as a string that equal terms share: the constructors and the
-- names.
fingerprint :: Distinct n => Core n -> String
fingerprint (Var x) = "v" <> show (Foil.nameId x)
fingerprint (Node sig) =
  show (bimap (const ()) (const ()) sig)
    <> "(" <> intercalate "," (bifoldMap scoped (pure . fingerprint) sig) <> ")"
  where
    scoped :: Distinct n' => ScopedCore n' -> [String]
    scoped (ScopedAST pat body) = case Foil.assertDistinct pat of
      Foil.Distinct ->
        [ "\\" <> intercalate "," [ show (Foil.nameId x) | (_, x) <- patternNames pat ] <> "." <> fingerprint body ]

-- * Types of neutrals

-- | The type of a neutral, read off its head and its eliminations: an
-- application has the codomain of its function's type at the argument, a
-- projection the component of the pair's Σ type, a path induction the
-- motive at its endpoints. A glued head keeps its declared type. An
-- elimination of a neutral whose type is restricted is restricted by the
-- same elimination of the terms: under @ϕ@, a neutral @f : (X → A) [ϕ ↦ g]@
-- is @g@, so @f a : A [ϕ ↦ g a]@. A neutral built by evaluation carries its
-- type ('AnnF'), so each step reads only the type of the neutral it
-- eliminates.
neutralType :: Distinct n => Scope n -> Context n -> Neutral n -> Value n
neutralType scope ctx (Neutral v) = case NbE.forceFolded v of
  NbE.VVar x -> entryType (lookupEntry x ctx)
  VAnn _ ty -> ty
  VApp f a ->
    let fTy = neutralType scope ctx (Neutral f)
    in case familyOf fTy of
      Just _ -> topeUniverse
      Nothing -> case piOf fTy of
        Just (Pi env _ _ _ ret) ->
          inherit fTy (\g -> appValue scope ctx g a) (codomainAt scope ctx env ret a)
        Nothing -> panicImpossible "an application of a neutral without a function type"
  VFirst p ->
    let ty = neutralType scope ctx (Neutral p)
    in inherit ty (firstValueIn scope ctx) $ case NbE.force (stripRestrictions ty) of
      VTypeSigma _ _ a _ -> a
      VCubeProduct a _ -> a
      _ -> panicImpossible "a first projection of a neutral without a pair type"
  VSecond p ->
    let ty = neutralType scope ctx (Neutral p)
    in inherit ty (secondValueIn scope ctx) $ case NbE.force (stripRestrictions ty) of
      VTypeSigma env _ _ b -> codomainAt scope ctx env b (firstValue p)
      VCubeProduct _ b -> b
      _ -> panicImpossible "a second projection of a neutral without a pair type"
  VIdJ tA a tC d x p ->
    let motive = appValue scope ctx (appValue scope ctx tC x) p
        mpathTy = neutralType scope ctx <$> asNeutral p
    in maybe motive (\ty -> inherit ty (idJValueIn scope ctx tA a tC d x) motive) mpathTy
  _ -> panicImpossible "a non-neutral value in Neutral"
  where
    inherit from eliminate ty = case restrictionsOf from of
      [] -> ty
      rs -> NbE.vnode (TypeRestrictedF ty [ (tope, eliminate t) | (tope, t) <- rs ])
