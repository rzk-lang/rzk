-- The scope-extension evidence on 'sinkDeclGroups' (a coercion) is its
-- soundness contract, not an argument it can consume, so GHC calls it
-- redundant. It stays.
{-# OPTIONS_GHC -fno-warn-name-shadowing -fno-warn-redundant-constraints #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE PatternSynonyms     #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Declarations, sections, commands, and the public entry points.
--
-- A top-level entry is a name bound in the outermost scope, so the scope /grows/
-- as a module is checked: each @#define@, @#postulate@ and @#assume@ enters a
-- binder and the rest of the module is checked under it. The driver is therefore
-- written in continuation-passing style, and the result is packaged with the scope
-- it was produced in ('Checked').
--
-- That also gives sections their shape. A @#assume@d assumption is an ordinary
-- binder, and closing the section abstracts it out of the definitions that used it
-- (@makeAssumptionExplicit@), rewriting the later definitions to apply them to it.
module Rzk.TypeCheck.Decl where

import           Control.Monad             (forM, forM_, unless, when)
import           Control.Monad.Except      (catchError)
import           Data.Data                 (Data, cast)
import           Control.Monad.Reader      (ask, asks, local)
import           Data.List                 (intercalate)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet              as IntSet
import qualified Data.Map                  as Map
import           Debug.Trace               (trace)
import           Unsafe.Coerce             (unsafeCoerce)

import           Control.Monad.Foil        (DExt, Distinct, NameBinder)
import qualified Control.Monad.Foil        as Foil
import           Control.Monad.Free.Foil   (AST (Var), ScopedAST (..))

import           Language.Rzk.Foil.Convert (Env, toTerm)
import           Language.Rzk.Data         (foldData)
import           Language.Rzk.Foil.Syntax
import           Language.Rzk.Foil.Names   (Binder (..), TModality (..),
                                            VarIdent, binderName, markUnresolved,
                                            varIdent, varIdentAt)
import qualified Language.Rzk.Syntax       as Rzk
import           Rzk.Data.Role
import           Rzk.TypeCheck.Context
import           Rzk.TypeCheck.Decl.Data
import           Rzk.TypeCheck.Display
import           Rzk.TypeCheck.Error
import           Rzk.TypeCheck.Eval
import           Rzk.TypeCheck.Judgements
import qualified Rzk.TypeCheck.Fragment.RSTT as RSTT
import           Rzk.TypeCheck.Schematic (recordSchematicDeclaration)
import           Rzk.TypeCheck.MetaPrefix
import           Rzk.TypeCheck.Monad
import           Rzk.TypeCheck.Render
import           Rzk.TypeCheck.Unify       (unifyTerms)

-- * Declarations

-- FIXME: merge with VarInfo
data Decl n = Decl
  { declName         :: VarIdent
    -- ^ the surface name, as the user wrote it (with its source position)
  , declNameOf       :: Foil.Name n
    -- ^ the name it is bound to in the top-level scope
  , declType         :: TermT n
  , declValue        :: Maybe (TermT n)
  , declIsAssumption :: Bool
  , declUsedVars     :: [Foil.Name n]
  , declLocation     :: Maybe LocationInfo
  }

-- | A declaration sinks along a scope extension by coercion, like the
-- context does (see the note in "Rzk.TypeCheck.Context"); the proof
-- obligation is discharged field by field.
instance Foil.Sinkable Decl where
  sinkabilityProof rename decl = decl
    { declNameOf = rename (declNameOf decl)
    , declType = Foil.sinkabilityProof rename (declType decl)
    , declValue = Foil.sinkabilityProof rename <$> declValue decl
    , declUsedVars = rename <$> declUsedVars decl
    }

sinkDecl :: DExt n l => Decl n -> Decl l
sinkDecl = Foil.sink

-- | Sinking a whole list is a coercion too, with no per-element rebuild.
sinkDecls :: DExt n l => [Decl n] -> [Decl l]
sinkDecls = Foil.sink1

-- | The per-file groups also sink by coercion. 'Foil.sink1' cannot
-- see through the pair (its element must be the sunk type itself), but the
-- sinkability argument is the same: only the declarations mention the scope.
sinkDeclGroups :: DExt n l => [(FilePath, [Decl n])] -> [(FilePath, [Decl l])]
sinkDeclGroups = unsafeCoerce

-- | What a run of the checker produced: the top-level scope, the declarations in
-- it, and the errors found.
--
-- The scope is existential, and the declarations live in it. Anything that wants
-- to /resume/ from a checked prefix (the LSP's incremental path) keeps the whole
-- package and carries on from that context; anything that only displays them reads
-- them through the context's naming.
data Checked where
  Checked
    :: Distinct n
    => Context n
    -> [(FilePath, [Decl n])]
    -> [TypeErrorInScopedContext]
    -> [CheckWarning]
    -> Checked

-- * Entering a top-level entry

-- | Bind a top-level entry and run the rest of the module under it.
withTopLevel
  :: Distinct n
  => VarIdent            -- ^ the surface name
  -> TermT n             -- ^ its type
  -> Maybe (TermT n)     -- ^ its value, for a definition
  -> Bool                -- ^ is it an assumption (a @#assume@)?
  -> [Foil.Name n]       -- ^ the variables it declared it uses
  -> Maybe (DataRole n)  -- ^ its role for a @#data@ declaration, if any
  -> (forall l. (DExt n l, Distinct l) => NameBinder n l -> Decl l -> TypeCheck l r)
  -> TypeCheck n r
withTopLevel name ty mval isAssumption usedVars mrole k = do
  checkTopLevelDuplicate name
  metaPrefix <- metaPrefixOf ty
  recordMetaPrefixUses name ty mval
  -- Postulates and failed definitions supply assumptions, so require ext-style types.
  RSTT.recordFragmentUses name ty mval
    (isAssumption || maybe True (const False) mval)
  schematicStatus <- recordSchematicDeclaration name ty mval
  ctx <- ask
  Foil.withFresh (ctxScope ctx) $ \binder -> do
    let info = VarInfo
          { varType = ty
          , varValue = mval
          , varModality = Id
          , varModAccum = Id
          , varOrig = BinderVar (Just name)
          , varIsAssumption = isAssumption
          , varIsTopLevel = True
          , varDeclaredAssumptions = usedVars
          , varLocation = ctxLocation ctx
          , varDataRole = mrole
          , varSchematicStatus = schematicStatus
          , varMetaPrefix = metaPrefix
          }
        ctx' = recordInSection (Foil.nameOf binder) (enterBinder binder info [] ctx)
        decl = Decl
          { declName = name
          , declNameOf = Foil.nameOf binder
          , declType = Foil.sink ty
          , declValue = Foil.sink1 mval
          , declIsAssumption = isAssumption
          , declUsedVars = Foil.sink1 usedVars
          , declLocation = ctxLocation ctx
          }
    inContext ctx' (k binder decl)

-- | Record a new entry in the innermost open section.
recordInSection :: Foil.Name n -> Context n -> Context n
recordInSection name ctx = ctx
  { ctxSections = case ctxSections ctx of
      []       -> [SectionInfo Nothing [name] []]
      s : rest -> s { sectionEntries = name : sectionEntries s } : rest
  }

-- * Sections

startSection :: Maybe Rzk.SectionName -> TypeCheck n a -> TypeCheck n a
startSection name = local $ \ctx -> ctx
  { ctxSections = SectionInfo name [] [] : ctxSections ctx }

-- | Include dependencies through types, e.g. @#compute x@ uses both
-- @x : A@ and @A : U@.
closeUnderTypes :: (Foil.Name n -> [Foil.Name n]) -> [Foil.Name n] -> Foil.NameSet n
closeUnderTypes typeNames = go Foil.emptyNameSet
  where
    go seen [] = seen
    go seen (x : xs)
      | Foil.nameSetMember x seen = go seen xs
      | otherwise = go (Foil.nameSetInsert x seen) (typeNames x <> xs)

-- | These commands do not introduce declarations. Keep their uses separate
-- so they never add parameters to definitions or discharge a @uses@ clause.
withCommandUses :: [Term n] -> TypeCheck n a -> TypeCheck n a
withCommandUses terms = local $ \ctx -> ctx
  { ctxSections = case ctxSections ctx of
      [] -> []
      s : rest -> s { sectionCommandUses = concatMap freeVarsOfTerm terms <> sectionCommandUses s } : rest
  }

-- | Close a section: abstract each of its assumptions out of the definitions that
-- used it, report the ones that went unused, and take the assumptions back out of
-- scope.
--
-- The definitions stay in scope, with their entries rewritten to take the
-- assumption as an explicit parameter. The assumptions' names stay in the /scope
-- index/ — a scope only ever grows — but they are removed from the surface-name map
-- and from the list of what is in scope, so they can no longer be referred to,
-- shown, or shadowed.
endSection
  :: Distinct n
  => [TypeErrorInScopedContext]
  -> TypeCheck n ([Decl n], [TypeErrorInScopedContext], Context n)
endSection errs = do
  ctx <- ask
  let (entries, uses) = case ctxSections ctx of
        []    -> ([], [])
        s : _ -> (sectionEntries s, sectionCommandUses s)
      commandUses = closeUnderTypes (freeVarsOfTermT . varType . (`lookupVarInfo` ctx)) uses
      infos = [ (name, lookupVarInfo name ctx) | name <- entries ]

  -- In lenient (hole-checking) mode an as-yet-unfilled hole may still come to use a
  -- declared variable, so we tolerate the unused-variable diagnostics wherever such
  -- a hole is present anywhere in the section. This covers both an unused section
  -- assumption and an unused 'uses' variable, and crucially a hole-free definition
  -- whose body refers to an in-progress (hole-bearing) one: its 'uses' reads as
  -- unused only because the referenced definition is incomplete. Strict mode (the
  -- default, and CI) keeps reporting both.
  lenient <- not <$> asks ctxHolesAreErrors
  let sectionHasHole = any (maybe False containsHole . varValue . snd) infos
      tolerateUnused = lenient && sectionHasHole

  (kept0, errs') <- collectSectionDecls commandUses tolerateUnused errs [] infos
  -- Section abstraction changes dependency signatures and applications.
  modifyLog $ \log -> log { logSchematicCache = IntSet.empty, logSchematicObjectFamilies = IntMap.empty }

  -- Abstracting over the section's assumptions rewrote the entries' types,
  -- which can change their meta-parameter prefix (an assumption such as
  -- funext becomes a leading meta parameter), so recompute it.
  kept <- forM kept0 $ \(name, info) -> do
    metaPrefix <- metaPrefixOf (varType info)
    pure (name, info { varMetaPrefix = metaPrefix })

  loc <- asks ctxLocation
  let decls = map (toDecl loc) kept
      assumptions = [ name | (name, info) <- infos, varIsAssumption info ]
      isAssumption v = any (sameName v) assumptions
      -- the names the section's assumptions were written with, which leave scope
      assumedNames =
        [ x | (_, info) <- infos, varIsAssumption info
            , Just x <- [binderName (varOrig info)] ]

      -- the definitions of the section are now abstracted over its assumptions
      ctx' = foldr (uncurry insertVarInfo) ctx
        { ctxSections = closeInnermost (ctxSections ctx)
        , ctxBound = filter (not . isAssumption) (ctxBound ctx)
        , ctxNamed = Map.filter (not . isAssumption) (ctxNamed ctx)
        , ctxShadow = foldr Map.delete (ctxShadow ctx) assumedNames
        } kept

      -- The section's definitions outlive it, so the enclosing section adopts
      -- them: closing /that/ one must see them too, and abstract them over its own
      -- assumptions in turn.
      closeInnermost sections = case drop 1 sections of
        []       -> []
        s : rest -> s
          { sectionEntries = reverse (map fst kept) <> sectionEntries s
          , sectionCommandUses = outerUses <> sectionCommandUses s
          } : rest
      outerUses = [ v | v <- Foil.nameSetToList commandUses
                      , varIsAssumption (lookupVarInfo v ctx), not (isAssumption v) ]

  -- only issue unused-variable errors if there were none before in the section
  unusedErrors <- fmap concat $ forM decls $ \decl -> do
    let unusedUsedVars = [ v | v <- declUsedVars decl, isAssumption v ]
    if null errs && not (null unusedUsedVars) && not tolerateUnused
      then local (\c -> c { ctxLocation = declLocation decl }) $ do
        err <- typeErrorHere (TypeErrorUnusedUsedVariables unusedUsedVars (declNameOf decl))
        return [err]
      else return []

  pure (decls, errs' <> unusedErrors, ctx')
  where
    sameName a b = Foil.nameId a == Foil.nameId b

    -- The entry records where it was declared; the section-close location is
    -- only the fallback (previously every declaration of a section carried
    -- the #end-time location, i.e. the last command's line).
    toDecl loc (name, info) = Decl
      { declName = case varOrig info of
          BinderVar (Just x) -> x
          _                  -> "_"
      , declNameOf = name
      , declType = varType info
      , declValue = varValue info
      , declIsAssumption = varIsAssumption info
      , declUsedVars = varDeclaredAssumptions info
      , declLocation = case varLocation info of
          Just declaredAt -> Just declaredAt
          Nothing         -> loc
      }

-- | An error, captured in the current context (rather than thrown).
typeErrorHere :: Distinct n => TypeError n -> TypeCheck n TypeErrorInScopedContext
typeErrorHere err = do
  ctx <- ask
  pure (TypeErrorInScopedContext ctx err)

-- | Turn the section's entries into declarations, abstracting each assumption out
-- of the definitions that follow it.
--
-- The entries come newest first, so the definitions accumulated in @recent@ are
-- exactly those that could have used the assumption currently being processed.
collectSectionDecls
  :: Distinct n
  => Foil.NameSet n                      -- ^ assumptions used by commands
  -> Bool                                -- ^ tolerate unused variables
  -> [TypeErrorInScopedContext]
  -> [(Foil.Name n, VarInfo n)]          -- ^ the definitions seen so far (oldest last)
  -> [(Foil.Name n, VarInfo n)]          -- ^ the entries still to process (newest first)
  -> TypeCheck n ([(Foil.Name n, VarInfo n)], [TypeErrorInScopedContext])
collectSectionDecls _ _tolerate errs recent [] = pure (recent, errs)
collectSectionDecls commandUses tolerate errs recent (entry@(name, info) : rest)
  | varIsAssumption info = do
      (use, recent') <- makeAssumptionExplicit entry recent
      unusedErr <- case use of
        AssumptionUsed -> return []
        AssumptionUnused
          | null errs && not tolerate && not (Foil.nameSetMember name commandUses) ->
              local (\c -> c { ctxLocation = varLocation info }) $
                pure <$> typeErrorHere (TypeErrorUnusedVariable name (varType info))
          | otherwise -> return []
      collectSectionDecls commandUses tolerate (errs <> unusedErr) recent' rest
  | otherwise =
      collectSectionDecls commandUses tolerate errs (entry : recent) rest

-- | Whether an assumption was taken up by (abstracted into) any definition
-- that followed it in its section.
data AssumptionUse = AssumptionUsed | AssumptionUnused

-- | Abstract an assumption out of the definitions that depend on it, and
-- rewrite later uses of those definitions to supply the assumption.
-- Dependencies present only through other names' types need @uses@;
-- explicit occurrences in the written type or body need no such clause.
-- Datatype formers abstracted with their family are exempt from this check.
makeAssumptionExplicit
  :: forall n. Distinct n
  => (Foil.Name n, VarInfo n)
  -> [(Foil.Name n, VarInfo n)]
  -> TypeCheck n (AssumptionUse, [(Foil.Name n, VarInfo n)])
makeAssumptionExplicit (a, aInfo) entries = do
    -- A #data family closes over a section assumption uniformly: its type
    -- former is abstracted whenever any entry of the family uses the
    -- assumption, even though the former's own type (params → U) cannot
    -- mention it. Abstracting the former rewrites every later use of it to
    -- an application, so the constructors and eliminators (which all
    -- mention the former) follow through the ordinary deep-use path; not
    -- forcing the former would leave one unparameterised type inhabited by
    -- constructors of every instantiation.
    forced <- fmap concat $ forM entries $ \(_x, xInfo) ->
      case varDataRole xInfo of
        Nothing   -> pure []
        Just role -> do
          inTy <- freeVarsDeep (varType xInfo)
          pure [ Foil.nameId (dataRoleDataType role) | a `elemName` inTy ]
    go forced entries
  where
    go _ [] = pure (AssumptionUnused, [])
    go forced ((x, xInfo) : xs) = do
      scope <- asks ctxScope
      -- Two notions of use, and the difference between them is what 'implicit' means.
      -- The deep one follows the types of the variables the entry mentions, so it sees
      -- a dependency the entry never names; the shallow one is a syntactic occurrence.
      deepVars <- do
        inTy <- freeVarsDeep (varType xInfo)
        inVal <- concat <$> traverse freeVarsDeep (varValue xInfo)
        pure (inTy <> inVal)
      -- The syntactic check reads the declaration as the user wrote it, from the
      -- context — not the entry, which the assumptions abstracted before this one have
      -- already rewritten (and which therefore mentions them).
      written <- asks (lookupVarInfo x)
      let forcedFormer = Foil.nameId x `elem` forced
          hasAssumption = forcedFormer || a `elemName` deepVars
          inTypeSyntactically = a `elemName` freeVarsOfTermT (varType written)
          inBodySyntactically = any (elemName a . freeVarsOfTermT) (varValue written)
          declared = a `elemName` varDeclaredAssumptions xInfo
          -- used, but never written down: neither in the type, nor in the body, nor in
          -- the 'uses' clause. A forced type former is exempt: the use lives in its
          -- constructors, which have their own declarations.
          implicit = and
            [ hasAssumption
            , not (inTypeSyntactically || inBodySyntactically)
            , not declared
            , not forcedFormer
            ]
      if hasAssumption
        then do
          when implicit $
            issueTypeError $ TypeErrorImplicitAssumption (a, varType aInfo) x
          let xInfo' = abstractOver scope a aInfo xInfo
              xs' = map (fmap (applyToAssumption scope a (x, xInfo'))) xs
          (_use, xs'') <- go forced xs'
          return (AssumptionUsed, (x, xInfo') : xs'')
        else do
          (use, xs'') <- go forced xs
          return (use, (x, xInfo) : xs'')

-- | Give an entry the assumption as an explicit parameter.
abstractOver
  :: Distinct n
  => Foil.Scope n -> Foil.Name n -> VarInfo n -> VarInfo n -> VarInfo n
abstractOver scope a aInfo info = info
  { varSchematicStatus = SchematicUnchecked
  , varType = newType
  , varValue = fmap abstractValue (varValue info)
  , varModality = Id
  , varModAccum = Id
  , varDeclaredAssumptions =
      filter (\v -> Foil.nameId v /= Foil.nameId a) (varDeclaredAssumptions info)
  -- All products of a #data depend on the datatype (deeply, through their
  -- types), so a section assumption is abstracted over all of them
  -- uniformly, and the spine layouts the ι-rule relies on shift together.
  , varDataRole = bumpDataRoleParams <$> varDataRole info
  }
  where
    orig = varOrig aInfo
    newType =
      abstractName scope a (varType info) $ \binder body ->
        typeFunT orig Id (varType aInfo) Nothing (ScopedAST binder body)
    abstractValue value =
      abstractName scope a value $ \binder body ->
        lambdaT newType orig Nothing (ScopedAST binder body)

-- | Rewrite every use of a definition into an application of it to the assumption
-- it has just been abstracted over.
applyToAssumption
  :: Distinct n
  => Foil.Scope n -> Foil.Name n -> (Foil.Name n, VarInfo n) -> VarInfo n -> VarInfo n
applyToAssumption scope a (defName, defInfo) info
  | varIsAssumption info = info
  | otherwise = info
      { varSchematicStatus = SchematicUnchecked
      , varType = rewrite (varType info)
      , varValue = rewrite <$> varValue info
      }
  where
    applied = appT (varType defInfo) (Var defName) (Var a)
    rewrite = substituteName scope defName applied

-- * Commands

countCommands :: Integral a => [Rzk.Command] -> a
countCommands = fromIntegral . length

setOption :: Distinct n => String -> String -> TypeCheck n a -> TypeCheck n a
setOption "verbosity" = \case
  "debug"   -> localVerbosity Debug
  "normal"  -> localVerbosity Normal
  "silent"  -> localVerbosity Silent
  _ -> const $
    issueTypeError $ TypeErrorOther "unknown verbosity level (use \"debug\", \"normal\", or \"silent\")"
setOption "render" = \case
  "svg"   -> localRenderBackend (Just RenderSVG)
  "latex" -> localRenderBackend (Just RenderLaTeX)
  "none"  -> localRenderBackend Nothing
  _ -> const $
    issueTypeError $ TypeErrorOther "unknown render backend (use \"svg\", \"latex\", or \"none\")"
-- Render the shape only, hiding the proof term (drop the <title> everywhere and
-- blank interior labels), so a worked term can be shown as the cell it builds
-- without giving the term away.
setOption "render-hide-term" = \case
  "yes" -> localHideTerm True
  "no"  -> localHideTerm False
  _ -> const $
    issueTypeError $ TypeErrorOther "unknown value for \"render-hide-term\" (use \"yes\" or \"no\")"
setOption "rstt-safe" = \mode -> case RSTT.parseRSTTSafeMode mode of
  Just setting -> local $ \ctx -> ctx { ctxRSTTSafe = setting }
  Nothing -> const $ issueTypeError $ TypeErrorOther "unknown rstt-safe mode (use warn, error, or off)"
-- Opt-in: overhang checking adds a solver query per face or guard.
setOption "warn-overhang" = \case
  "yes" -> localWarnOverhang True
  "no"  -> localWarnOverhang False
  _ -> const $
    issueTypeError $ TypeErrorOther "unknown value for \"warn-overhang\" (use \"yes\" or \"no\")"
-- The sensitivity of the meta-parameter layer check (see
-- "Rzk.TypeCheck.MetaPrefix"); strict by default.
setOption "warn-meta-prefix" = \case
  "off"        -> localMetaPrefixSensitivity MetaPrefixOff
  "structural" -> localMetaPrefixSensitivity MetaPrefixStructural
  "strict"     -> localMetaPrefixSensitivity MetaPrefixStrict
  _ -> const $
    issueTypeError $ TypeErrorOther "unknown value for \"warn-meta-prefix\" (use \"off\", \"structural\", or \"strict\")"
-- A tope family not included in its declared domain is read as the
-- intersection with the domain; the warning says so. On by default.
setOption "warn-tope-family-domain" = \case
  "yes" -> localWarnTopeFamilyDomain True
  "no"  -> localWarnTopeFamilyDomain False
  _ -> const $
    issueTypeError $ TypeErrorOther "unknown value for \"warn-tope-family-domain\" (use \"yes\" or \"no\")"
-- Standalone fragment settings; active safe mode enables these checks.
setOption "warn-free-standing-restriction" = \case
  "yes" -> localWarnFreeStandingRestriction True
  "no"  -> localWarnFreeStandingRestriction False
  _ -> const $
    issueTypeError $ TypeErrorOther "unknown value for \"warn-free-standing-restriction\" (use \"yes\" or \"no\")"
setOption "warn-shape-dependency" = \case
  "yes" -> localWarnShapeDependency True
  "no"  -> localWarnShapeDependency False
  _ -> const $
    issueTypeError $ TypeErrorOther "unknown value for \"warn-shape-dependency\" (use \"yes\" or \"no\")"
setOption "warn-meta-binder" = \case
  "yes" -> localWarnMetaBinder True
  "no"  -> localWarnMetaBinder False
  _ -> const $
    issueTypeError $ TypeErrorOther "unknown value for \"warn-meta-binder\" (use \"yes\" or \"no\")"
setOption optionName = const $ const $
  issueTypeError $ TypeErrorOther ("unknown option " <> show optionName)

unsetOption :: Distinct n => String -> TypeCheck n a -> TypeCheck n a
unsetOption "verbosity" = localVerbosity (ctxVerbosity emptyContext)
unsetOption "render" = localRenderBackend (ctxRenderBackend emptyContext)
unsetOption "render-hide-term" = localHideTerm (ctxRenderHideTerm emptyContext)
unsetOption "rstt-safe" = local $ \ctx -> ctx { ctxRSTTSafe = ctxRSTTSafe emptyContext }
unsetOption "warn-overhang" = localWarnOverhang (ctxWarnOverhang emptyContext)
unsetOption "warn-meta-prefix" =
  localMetaPrefixSensitivity (ctxMetaPrefixSensitivity emptyContext)
unsetOption "warn-tope-family-domain" =
  localWarnTopeFamilyDomain (ctxWarnTopeFamilyDomain emptyContext)
unsetOption "warn-free-standing-restriction" =
  localWarnFreeStandingRestriction (ctxStandaloneWarnFreeStandingRestriction emptyContext)
unsetOption "warn-shape-dependency" =
  localWarnShapeDependency (ctxStandaloneWarnShapeDependency emptyContext)
unsetOption "warn-meta-binder" =
  localWarnMetaBinder (ctxStandaloneWarnMetaBinder emptyContext)
unsetOption optionName = const $
  issueTypeError $ TypeErrorOther ("unknown option " <> show optionName)

liftDeclResult :: Distinct n => Either String a -> TypeCheck n a
liftDeclResult = either (issueTypeError . TypeErrorOther) pure

paramToParamDecl :: Distinct n => Rzk.Param -> TypeCheck n [Rzk.ParamDecl]
paramToParamDecl = liftDeclResult . paramDeclsOf

addParams :: [Rzk.Param] -> Rzk.Term -> Rzk.Term
addParams []     = id
addParams params = Rzk.Lambda Nothing params

-- * @#data@ declarations
--
-- A @#data@ elaborates to ordinary top-level entries: the type former, one
-- entry per constructor, and the generated eliminators @ind-D@ and @rec-D@.
-- All of them are opaque (no value); computation is the ι-rule in
-- "Rzk.TypeCheck.Eval", driven by the 'DataRole's recorded here. The types
-- of the generated entries are built as /surface/ terms and pushed through
-- the ordinary 'elaborate' and 'typecheck', so nothing here constructs core
-- terms by hand.
--
-- The declaration grammar already covers the later stages; this checker
-- rejects what it does not support (cube and shape parameters and indices,
-- modal type fields, function-typed recursive fields).

-- | The index telescope of the sort. The sort must be @U@ (no indices) or a
-- Π-telescope of plain types ending in @U@.
dataSortIndicesM :: Distinct n => Rzk.DataSort -> TypeCheck n [SortIndex]
dataSortIndicesM = liftDeclResult . dataSortIndices

-- | The layer rule for the sort, on the elaborated form: every parameter and
-- index of a @#data@ must be a type. A cube point @(t : I)@ and a shape
-- point, in either spelling — named @(t : Φ)@ or inline @(t : I | φ)@ — are
-- rejected.
--
-- The surface checks in 'dataParamVars' and 'dataSortIndices' reject the
-- inline spelling only, because the other two are not recognisable
-- syntactically: @(t : Φ)@ looks exactly like a type-valued binder until @Φ@
-- is resolved. This check therefore walks the elaborated Π-telescope of the
-- sort, where a named shape has become the restricted binder @(t : I | Φ t)@
-- and a cube domain is recognisable by its sort, so the rule does not depend
-- on the spelling. The cube and tope /universes/ pass: a parameter of type
-- @CUBE@ or @I → TOPE@ ranges over cubes or shapes themselves, not over
-- their points, and the generic realisation
-- @#data Shape (I : CUBE) (phi : I → TOPE)@ depends on both.
--
-- The rule per position ('DomainKind' has the fine classification):
-- /parameters/ may be types, @CUBE@, @TOPE@, or plain tope families —
-- exactly the kinds of the meta-theoretic parameter layer of the Rzk paper
-- (a bare tope @(phi : TOPE)@ means the family @(phi : 1 → TOPE)@), which the
-- generic realisation @#data Shape (I : CUBE) (phi : I → TOPE)@ depends
-- on; /indices/ must be types, full stop. A family indexed by the cube
-- universe or by tope families is internal quantification over the
-- cube\/tope layers, which no written metatheory covers. The modal kinds
-- (@ᵒᵖ TOPE@, @♭ CUBE@, @♯ (I → TOPE)@, families into them, …) are
-- parameters too, as in a @#define@. This is part of the experimental
-- modal layer: the parameter layer has no modal account yet, but the
-- parameters are uniform, so the generated eliminators only abstract over
-- them, as a @#define@ with the same parameters would.
--
-- Rejecting is deliberate, not an accident of implementation. The generated
-- eliminators for a cube parameter or index are pointwise and look
-- plausible, but no metatheory is written down for an inductive family over
-- a shape — unlike shape /fields/, which are the representability rule of
-- Kudasov's 2021 note — and a family over a shape is what extension types
-- are for. A rejection can be relaxed later; an acceptance cannot be
-- revoked.
checkDataSortLayers
  :: Distinct n => [Rzk.ParamDecl] -> [SortIndex] -> TermT n -> TypeCheck n ()
checkDataSortLayers paramDecls sortIndices = go positions
  where
    positions =
      [ (True, spelledParam p) | p <- paramDecls ]
        <> [ (False, Rzk.printTree (sortIndexType si)) | si <- sortIndices ]
    spelledParam = \case
      Rzk.ParamTermType _ _ ty -> Rzk.printTree ty
      p                        -> Rzk.printTree p
    go :: Distinct m => [(Bool, String)] -> TermT m -> TypeCheck m ()
    go [] _ = pure ()
    go ((isParam, spelled) : rest) ty = whnfT ty >>= \case
      TypeFunT _ty orig md param mtope ret -> do
        let position
              | isParam   = "a parameter of a #data must be a type, CUBE, TOPE, or a tope family, got "
              | otherwise = "an index of a #data sort must be a type, got "
            reject kind = issueTypeError $ TypeErrorOther $
              position <> kind <> ": " <> spelled
        case mtope of
          Just _  -> reject "a shape"
          Nothing -> classifyDomain param >>= \case
            DomainType         -> pure ()
            DomainCubeUniverse | isParam -> pure ()
            DomainTopeUniverse | isParam -> pure ()
            DomainTopeFamily   | isParam -> pure ()
            DomainModalTope    | isParam -> pure ()
            kind               -> reject (domainKindName kind)
        inScope orig md param ret (go rest)
      _ -> panicImpossible "#data sort has fewer Π binders than parameters and indices"

dataParamVarsM :: Distinct n => [Rzk.Param] -> TypeCheck n [Rzk.VarIdent]
dataParamVarsM = liftDeclResult . dataParamVars

-- | A constructor field.
--
-- Plain typed fields @(x : A)@ and cube and shape fields are accepted, in
-- every spelling and also under a modality (@(t :♭ I | φ)@, @(t :♭ I)@,
-- @(t :♭ Φ)@); modal /type/ fields are not, and since that distinction is
-- not recognisable on the surface it is decided by
-- 'checkDataConFieldLayers' after elaboration. What a shape field means,
-- and why it is sound, is worth stating precisely, because the
-- neighbouring constructions are not.
--
-- A shape is a predicate on a cube, spelled @I -> TOPE@ as @Δ¹@ and @Λ²₁@ are,
-- and a field may name one (@(t : Φ)@), give a bare cube (@(t : I)@, the shape
-- whose tope is @⊤@), or write the shape inline (@(t : I | φ)@). A shape field
-- alone imposes no face equations; directed faces are written separately by
-- restricting the constructor result. All three field spellings are accepted.
--
-- A shape field makes the declared type the /shape realisation/ @⌈{t : I | φ}⌉@:
-- @#data D := c (t : I | φ)@ is freely generated by a Φ-indexed family of
-- points with no identifications between them, and the generated recursor
--
-- > rec-D : (C : U) → ((t : I | φ) → C) → D → C
--
-- is exactly the representability rule of Kudasov's 2021 note, §4 "Shapes as
-- types" (<https://fizruk.github.io/files/%5Bnotes%5D%20N.Kudasov.%20Booleans%2C%20coproducts%20and%20shape%20types%20in%20type%20theory%20for%20synthetic%20%E2%88%9E-categories.pdf Booleans, coproducts and shape types in type theory for synthetic ∞-categories>):
-- elimination into an /extension type/, with strict computation
-- @rec-D C m (c p) ≡ m p@ on a syntactic point. Nothing is asked of @C@, so
-- no Segal or covariance condition appears, and nothing here produces a cube
-- term from type-layer data: a point goes /into/ a constructor and the
-- eliminator maps only /out/ into types. 'Rzk.Match' on such a constructor
-- binds the cube variable and brings φ into the branch's context, which is
-- where a tope belongs.
--
-- The shape realisation rule must not be confused with these neighbouring
-- constructions:
--
-- * __Directed faces__ use restricted constructor results. The supported
--   fragment is unindexed and non-recursive, with previous-constructor
--   applications as boundary terms and correspondingly restricted methods.
-- * __Modal type fields__, below.
--
-- Cube and shape /parameters/ and /indices/ go the other way: rejected in
-- every spelling. The inline spelling falls to the surface checks in
-- 'dataParamVars' and 'dataSortIndices'; the named and bare-cube spellings
-- look like type-valued binders on the surface and are caught by
-- 'checkDataSortLayers' on the elaborated sort, so the rule does not depend
-- on the spelling.
-- | Modal /type/ fields are deferred; modal /cube/ and /shape/ fields are
-- accepted. The line between them is drawn by recursion, not by \"crisp
-- induction\".
--
-- A modal field of any kind is an ordinary constructor argument sitting
-- under a lock; the ordinary eliminator suffices for it, binding the field
-- with its modality so the lock discipline applies inside a branch, and no
-- new principle is involved. /Crisp induction/ — eliminating a crisp
-- @x :♭ D@ by cases — is a separate principle that @#data@ does not
-- provide either way.
--
-- What does distinguish the kinds is that a type field can be /recursive/,
-- and the recursion and positivity bookkeeping ('dataConSurface' collects
-- @fieldTypes@ and the probe from plain 'Rzk.ParamTermType' declarations
-- only) does not see through a modal binder: a modal recursive field would
-- silently evade the positivity probe and the induction-hypothesis
-- machinery. A cube or shape field cannot be recursive — its domain is not
-- a type — so nothing is evaded, and the modal form is as safe as the
-- plain one.
modalFieldError :: Distinct n => Rzk.VarIdent -> TypeCheck n a
modalFieldError cname = issueTypeError $ TypeErrorOther $
  "modal type fields are not supported yet in constructor " <> Rzk.printTree cname

-- | The field rule, on the elaborated form: a constructor field must be a
-- type, a cube point, or a shape. That is the realisation fragment of
-- Kudasov's 2021 note — points go /into/ constructors and the eliminator
-- maps out into types — and nothing beyond it: a field of the cube universe,
-- of a tope-family kind, or of a modal cube or tope kind would /store/ a cube- or
-- tope-layer citizen inside type-layer data, which no written metatheory
-- covers ('DomainKind' names the rejected kinds).
--
-- The modal spelling adds one distinction the surface cannot make:
-- @(t :♭ Δ¹)@ and @(x :♭ A)@ are the same surface form
-- ('Rzk.ParamPatternModalType'), and only elaboration tells a named shape
-- from a type. A modal binder with a cube or shape domain is an ordinary
-- (modal) cube or shape field; with a type domain it is rejected
-- ('modalFieldError'). The check walks the elaborated constructor
-- Π-telescope past the parameters, exactly as 'checkDataSortLayers' does
-- for the sort.
checkDataConFieldLayers
  :: Distinct n
  => Rzk.VarIdent -> Int -> [Rzk.ParamDecl] -> TermT n -> TypeCheck n ()
checkDataConFieldLayers = checkDataConFields OrdinaryData

checkDataConFields
  :: Distinct n
  => DataDeclKind -> Rzk.VarIdent -> Int -> [Rzk.ParamDecl] -> TermT n -> TypeCheck n ()
checkDataConFields declKind cname numParams fields ty =
  () <$ dataConFieldLayers declKind cname numParams fields ty

dataConFieldLayers
  :: Distinct n
  => DataDeclKind -> Rzk.VarIdent -> Int -> [Rzk.ParamDecl] -> TermT n -> TypeCheck n [DataFieldLayer]
dataConFieldLayers declKind cname numParams fieldDecls =
  go (replicate numParams Nothing <> map fieldInfo fieldDecls)
  where
    fieldInfo d = Just (isModalTypeSpelling d, spelledField d)
    isModalTypeSpelling = \case
      Rzk.ParamTermModalType{} -> True
      _                        -> False
    spelledField = \case
      Rzk.ParamTermType _ _ ty -> Rzk.printTree ty
      d                        -> Rzk.printTree d
    go :: Distinct m => [Maybe (Bool, String)] -> TermT m -> TypeCheck m [DataFieldLayer]
    go [] _ = pure []
    go (checkInfo : rest) ty = whnfT ty >>= \case
      TypeFunT _ty orig md param mtope ret -> do
        layer <- forM checkInfo $ \(modalSpelled, spelled) -> case mtope of
          Just _  -> pure ShapeField
          Nothing -> classifyDomain param >>= \case
            DomainCubePoint -> pure ShapeField
            DomainType
              | modalSpelled -> modalFieldError cname
              | otherwise    -> pure TypeField
            kind -> issueTypeError $ TypeErrorOther $
              "a field of constructor " <> Rzk.printTree cname
                <> " must be a type, a cube point, or a shape, got "
                <> domainKindName kind <> ": " <> spelled
        when (declKind == DataWithDirectedFaces && layer == Just ShapeField) $ do
          unless (null rest) $ issueTypeError $ TypeErrorOther $
            "a shape must be the final field of directed constructor " <> Rzk.printTree cname
          checkDirectedShape cname ty
        more <- inScope orig md param ret (go rest)
        pure (maybe more (: more) layer)
      _ -> panicImpossible "constructor type has fewer Π binders than parameters and fields"

-- | Validate the cell and its face guards without assuming its shape tope.
checkDirectedShape :: Distinct n => Rzk.VarIdent -> TermT n -> TypeCheck n ()
checkDirectedShape con = \case
  TypeFunT _ _ Id domain mshape ret -> do
    cube <- nfTope domain
    unless (isCellCube cube) reject
    withBinder (BinderVar Nothing) Id cube $ \binder -> do
      let x = Foil.nameOf binder
          atX t = instantiate (Foil.sink t) (Var x)
          checkTope t = nfTope t >>= \nf -> unless (isCellTope x nf) reject
      forM_ mshape (\shape -> atX shape >>= checkTope)
      atX ret >>= \case
        TypeRestrictedT _ _ faces -> mapM_ (checkTope . fst) faces
        _                         -> pure ()
  _ -> reject
  where
    reject :: Distinct m => TypeCheck m ()
    reject = issueTypeError (TypeErrorOther (directedShapeError con))
    isCellCube = \case
      Cube2T{}           -> True
      CubeUnitT{}        -> True
      CubeProductT _ l r -> isCellCube l && isCellCube r
      _                  -> False
    isCellTope x = tope
      where
        tope = \case
          TopeTopT{}      -> True
          TopeBottomT{}   -> True
          TopeEQT _ l r   -> point l && point r
          TopeLEQT _ l r  -> point l && point r
          TopeAndT _ l r  -> tope l && tope r
          TopeOrT _ l r   -> tope l && tope r
          _               -> False
        point = \case
          Var v           -> v == x
          Cube2_0T{}      -> True
          Cube2_1T{}      -> True
          CubeUnitStarT{} -> True
          PairT _ l r     -> point l && point r
          FirstT _ p      -> point p
          SecondT _ p     -> point p
          CubeSupT _ l r  -> point l && point r
          CubeInfT _ l r  -> point l && point r
          _               -> False

dataConSurfaceM
  :: Distinct n
  => Rzk.VarIdent -> [Rzk.VarIdent] -> [Rzk.ParamDecl] -> Int -> Rzk.Constructor
  -> TypeCheck n DataConSurface
dataConSurfaceM name params decls arity =
  liftDeclResult . dataConSurface name params decls arity

-- | The assumptions an entry depends on, possibly only through the types of
-- what it mentions. The generated entries of a @#data@ declare these
-- dependencies, so that closing a section abstracts the assumption over all
-- of them uniformly instead of reporting an implicit assumption.
assumptionDepsOf :: TermT n -> TypeCheck n [Foil.Name n]
assumptionDepsOf ty = do
  ctx <- ask
  deep <- freeVarsDeep ty
  pure [ v | v <- deep, varIsAssumption (lookupVarInfo v ctx) ]

-- | Bind the products of one @#data@ declaration: the type former, the
-- constructors (checked in a scope where the type former exists), and the
-- generated eliminators @ind-D@ and @rec-D@.
withDataDecls
  :: forall n r. Distinct n
  => Maybe FilePath
  -> [Foil.Name n]        -- ^ the declared used variables
  -> Rzk.VarIdent         -- ^ the datatype name (surface)
  -> [Rzk.VarIdent]       -- ^ the parameter variables
  -> [Rzk.ParamDecl]      -- ^ the parameter telescope
  -> [SortIndex]          -- ^ the index telescope of the sort
  -> [DataConSurface]     -- ^ the constructors, preprocessed
  -> [Rzk.DataElim]       -- ^ the re-ascription clauses
  -> (forall l. (DExt n l, Distinct l) => [Decl l] -> TypeCheck l r)
  -> TypeCheck n r
withDataDecls path used name paramVars paramDecls sortIndices consData elims k = do
  safe <- asks rsttSafeEnabled
  when safe $ do
    loc <- asks ctxLocation
    recordCheckWarning $ RSTTScopeWarning RSTTInductive "inductive declaration" loc
  -- The type former's type spells the sort as written: params → indices → U.
  let sortTerm = foldr wrapIndex (Rzk.Universe Nothing) sortIndices
      wrapIndex (SortIndex mv ty) body = case mv of
        Just v  -> surfacePi v ty body
        Nothing -> surfaceArrow ty body
  dTyTerm <- elaborate (addParamDecls paramDecls sortTerm)
  dTy <- memoizeWHNF =<< typecheck dTyTerm universeT
  checkDataSortLayers paramDecls sortIndices dTy
  dDeps <- assumptionDepsOf dTy
  liftDeclResult $
    validateDirectedData (not (null used && null dDeps)) paramDecls consData
  withTopLevel (varIdentAt path name) dTy Nothing False
    (nubNames (used <> dDeps)) Nothing $ \dBinder dDecl ->
      bindCons (Foil.nameOf dBinder) (Foil.sink1 used) 0 [] consData [sinkDecl dDecl] $
        \dName usedL declsAcc -> bindElims dName usedL declsAcc
  where
    numParams  = length paramDecls
    numMethods = length consData
    declKind = dataDeclKind consData
    indexArity = length sortIndices

    bindCons
      :: forall m. DExt n m
      => Foil.Name m -> [Foil.Name m] -> Int
      -> [(Rzk.VarIdentToken, [DataFieldLayer])] -> [DataConSurface] -> [Decl m]
      -> (forall l. (DExt n l, Distinct l)
            => Foil.Name l -> [Foil.Name l] -> [Decl l] -> TypeCheck l r)
      -> TypeCheck m r
    bindCons dName usedHere _index _earlier [] acc kk = kk dName usedHere acc
    bindCons dName usedHere index earlier (con : rest) acc kk = do
      -- Directly recursive fields (type = the declared type applied to its
      -- parameters) are recognised syntactically and excluded from the
      -- probe; any other occurrence of the type in a field is an error.
      let dOccursIn t = any ((== Foil.nameId dName) . Foil.nameId) (freeVarsOfTerm t)
      probeT <- elaborate (dataConProbe con)
      -- An earlier constructor can hide a recursive occurrence, as in
      -- a field of type @point = point@ with the carrier inferred.
      when (declKind == DataWithDirectedFaces) $ do
        let refs = map Foil.nameId (freeVarsOfTerm probeT)
        when (any ((`elem` refs) . (Foil.nameId . declNameOf)) (drop 1 acc)) $
          issueTypeError $ TypeErrorOther $
            "a field of directed constructor " <> Rzk.printTree (dataConName con)
              <> " cannot depend on an earlier constructor"
      when (dOccursIn probeT) $ do
        -- Locate the offending field for a precise message: a positive but
        -- function-typed recursive field is meaningful and merely
        -- unsupported; anything else violates strict positivity.
        offending <- forM (dataConNonRec con) $ \ty -> do
          t <- elaborate ty
          pure (ty, dOccursIn t)
        funRec <- case [ ty | (ty, True) <- offending ] of
          ty : _ -> do
            let (domains, codomain) = surfacePiSpine ty
            domainsClean <- mapM (fmap (not . dOccursIn) . elaborate) domains
            pure (matchesDataApplied name paramVars indexArity codomain && and domainsClean)
          [] -> pure False
        issueTypeError $ TypeErrorOther $ if funRec
          then "constructor " <> Rzk.printTree (dataConName con)
            <> " has a function-typed recursive field; only directly recursive fields are supported for now"
          else "constructor " <> Rzk.printTree (dataConName con)
            <> " is not strictly positive: the declared type may occur in a field only as the type of the whole field"
      when (containsUniverse probeT) $ do
        loc <- asks ctxLocation
        recordCheckWarning $ LargeInductiveTypeWarning
          (varIdentAt path name)
          (varIdentAt path (dataConName con))
          loc
      conTyTerm <- elaborate (dataConType con)
      conTy <- memoizeWHNF =<< typecheck conTyTerm universeT
      layers <- dataConFieldLayers declKind (dataConName con) numParams (dataConFields con) conTy
      conDeps <- assumptionDepsOf conTy
      when (declKind == DataWithDirectedFaces) $ do
        unless (null conDeps) $ issueTypeError $ TypeErrorOther $
          "experimental directed HITs cannot use section assumptions"
        liftDeclResult $ validateDirectedFields name earlier con layers
      let earlier' = (identTokenOf (dataConName con), layers) : earlier
          conSort = case dataConSort con of
            DataConPoint  -> PointCon
            DataConPath{} -> PathCon
          role = DataRole dName numParams
            (DataConKind conSort index (length (dataConFields con))
              (map fst (dataConRecursive con)))
      withTopLevel (varIdentAt path (dataConName con)) conTy Nothing False
        (nubNames (usedHere <> conDeps)) (Just role) $ \_conBinder conDecl ->
          bindCons (Foil.sink dName) (Foil.sink1 usedHere) (index + 1) earlier' rest
            (sinkDecls acc <> [conDecl]) kk

    bindElims
      :: forall m. DExt n m
      => Foil.Name m -> [Foil.Name m] -> [Decl m] -> TypeCheck m r
    bindElims dName usedHere declsAcc = do
      ctx <- ask
      let isBound cand = case lookupNamed (varIdentAt path cand) ctx of
            Nothing -> False
            Just _  -> True
          avoid = identTokenOf name
            : map identTokenOf paramVars
            <> [ identTokenOf v | SortIndex (Just v) _ <- sortIndices ]
            <> concatMap dataConLocalNames consData
      -- Anonymous indices of the sort get fresh names; named ones keep the
      -- user's spelling (later index types may depend on them).
      let freshIx = freshIdentsWith isBound (length [ () | SortIndex Nothing _ <- sortIndices ]) avoid "i"
      let indexVars = go sortIndices freshIx
            where
              go [] _ = []
              go (SortIndex (Just v) _ : rest) fresh = v : go rest fresh
              go (SortIndex Nothing _ : rest) (f : fresh) = f : go rest fresh
              go (SortIndex Nothing _ : _) [] =
                error "impossible: not enough fresh index names"
          indexDecls =
            [ Rzk.ParamTermType Nothing (surfaceVar v) (sortIndexType si)
            | (v, si) <- zip indexVars sortIndices ]
          avoid' = map identTokenOf indexVars <> avoid
      let motiveV = freshIdentWith isBound avoid' "C"
          scrutV = freshIdentWith isBound (identTokenOf motiveV : avoid') "x"
      -- Distinct induction-hypothesis binders, one per recursive field of
      -- the widest constructor; separate methods reuse the same names.
      let maxRec = maximum (0 : map (length . dataConRecursive) consData)
          ihNames = freshIdentsWith isBound maxRec
            (identTokenOf motiveV : identTokenOf scrutV : avoid') "ih"
      -- Path endpoints and directed faces refer to named methods.
      let avoidM = map identTokenOf (motiveV : scrutV : ihNames) <> avoid'
          methodVars =
            if declKind == OrdinaryData then Nothing else Just $
              let go _ [] = []
                  go av (con : rest) =
                    let Rzk.VarIdentToken t = identTokenOf (dataConName con)
                        m = freshIdentWith isBound av ("m-" <> t)
                     in m : go (identTokenOf m : av) rest
               in go avoidM consData
      -- Binders of the inlined transport/apd spellings (rzk has no
      -- primitive transport, so the generated types spell it through idJ).
      let avoidM' = maybe [] (map identTokenOf) methodVars <> avoidM
      let endpointV = freshIdentWith isBound avoidM' "y"
          pathV = freshIdentWith isBound (identTokenOf endpointV : avoidM') "q"
      -- the inlined transport gets its own binder: it ends up nested inside
      -- a λ that binds 'endpointV' (the apd motive), and reusing the name
      -- there would shadow it
          transportV = freshIdentWith isBound
            (identTokenOf endpointV : identTokenOf pathV : avoidM') "y"
      pathData <- liftDeclResult $
        pathEndpointImages name paramVars consData ihNames methodVars
      faceData <- liftDeclResult $
        directedFaceImages consData methodVars
      -- The surface types of the eliminators and the path computation rules
      -- (see "Rzk.TypeCheck.Decl.Data"), pushed through the ordinary
      -- elaborator below just like any user-written type.
      let spec md = ElimSpec
            { esName = name, esModality = md
            , esParamVars = paramVars, esParamDecls = paramDecls
            , esIndexVars = indexVars, esIndexDecls = indexDecls, esMotiveV = motiveV
            , esScrutV = scrutV, esIhNames = ihNames, esMethodVars = methodVars
            , esEndpointV = endpointV, esPathV = pathV, esTransportV = transportV
            , esConsData = consData, esPathData = pathData, esFaceData = faceData }
          modalTerms = [ (md, elimTerms (spec md)) | md <- dataElimModalities consData ]
          generated = concat
            [ [ (md, ElimInd, elimIdent "ind" md name, indTypeTerm et)
              , (md, ElimRec, elimIdent "rec" md name, recTypeTerm et) ]
            | (md, et) <- modalTerms ]
          computes = concatMap (computeRules . snd) modalTerms
      (elimReasc, computeReasc) <- liftDeclResult $
        splitDataClauses name
        [ n | (_, _, n, _) <- generated ] (map fst computes) elims
      bindEliminators dName usedHere elimReasc computeReasc computes generated declsAcc

    bindEliminators
      :: forall m. DExt n m
      => Foil.Name m -> [Foil.Name m]
      -> [(Rzk.VarIdentToken, Rzk.Term)]
      -> [(Rzk.VarIdentToken, Rzk.Term)]
      -> [(Rzk.VarIdent, Rzk.Term)]
      -> [(TModality, ElimKind, Rzk.VarIdent, Rzk.Term)]
      -> [Decl m]
      -> TypeCheck m r
    bindEliminators _dName usedHere _elimReasc computeReasc computes [] acc =
      bindComputes usedHere computeReasc computes acc
    bindEliminators dName usedHere elimReasc computeReasc computes
        ((md, kind, elimName, elimTy) : rest) acc = do
      tyT <- elaborate elimTy
      canonical <- memoizeWHNF =<< typecheck tyT universeT
      ty' <- reascribe elimName canonical (lookup (identTokenOf elimName) elimReasc)
      deps <- assumptionDepsOf ty'
      withTopLevel (varIdentAt path elimName) ty' Nothing False
        (nubNames (usedHere <> deps))
        (Just (DataRole dName numParams (DataElimKind md numMethods indexArity kind))) $ \_ decl ->
          bindEliminators (Foil.sink dName) (Foil.sink1 usedHere)
            elimReasc computeReasc computes rest (sinkDecls acc <> [decl])

    -- | Bind the generated @compute-@ lemmas (one @ind@/@rec@ pair per
    -- path constructor), re-ascribing the ones a @compute with@ clause
    -- names, then hand the accumulated declarations to the continuation of
    -- 'withDataDecls'.
    bindComputes
      :: forall m. DExt n m
      => [Foil.Name m] -> [(Rzk.VarIdentToken, Rzk.Term)]
      -> [(Rzk.VarIdent, Rzk.Term)] -> [Decl m]
      -> TypeCheck m r
    bindComputes _used _reasc [] acc = k acc
    bindComputes usedHere reasc ((cname, cty) : rest) acc = do
      tyT <- elaborate cty
      canonical <- memoizeWHNF =<< typecheck tyT universeT
      ty' <- reascribe cname canonical (lookup (identTokenOf cname) reasc)
      deps <- assumptionDepsOf ty'
      withTopLevel (varIdentAt path cname) ty' Nothing False
        (nubNames (usedHere <> deps)) Nothing $ \_ decl ->
          bindComputes (Foil.sink1 usedHere) reasc rest
            (sinkDecls acc <> [decl])

    -- | Check a re-ascribed generated type (an eliminator's or a
    -- computation rule's) against the canonical one and pick the type to
    -- store. The user's spelling must be definitionally equal to the
    -- canonical type (checked with the type former and constructors in
    -- scope); definitionally equal types are interchangeable, so storing
    -- the user's spelling only changes how the entry's type is displayed,
    -- not what it accepts or computes.
    reascribe
      :: Distinct m
      => Rzk.VarIdent -> TermT m -> Maybe Rzk.Term -> TypeCheck m (TermT m)
    reascribe _entryName canonical Nothing = pure canonical
    reascribe entryName canonical (Just ty) = do
      tyT <- elaborate ty
      ty' <- memoizeWHNF =<< typecheck tyT universeT
      unifyTerms canonical ty' `catchError` \_ ->
        issueTypeError $
          TypeErrorReascribedTypeMismatch (varIdentAt path entryName) canonical ty'
      pure ty'

-- | Run a command, recording which one it is and where.
--
-- An error raised anywhere in the command (or in the rest of the module, which is
-- checked inside it) is /collected/ rather than thrown: the declarations made
-- before it stand, the error is reported, and the rest of the module is skipped.
-- The strict entry points turn the first collected error back into a thrown one.
withCommand
  :: Distinct n
  => Rzk.Command
  -> ([Decl n] -> [TypeErrorInScopedContext] -> TypeCheck n r)
  -> TypeCheck n r
  -> TypeCheck n r
withCommand command k action =
  local atCommand (checked `catchError` \err -> k [] [err])
  where
    checked = case duplicateBinders command of
      (dup, previous) : _ -> issueTypeError (TypeErrorRepeatedBinder dup previous)
      []                  -> action
    atCommand ctx = ctx
      { ctxCurrentCommand = Just command
      , ctxLocation = atCommandRange command <$> ctxLocation ctx
      }

-- | The binder leaves repeated within one binder /group/ of a surface
-- command: the parameter list of a λ, of a declaration, or of a constructor
-- (a single pattern's leaves are part of their group). Each hit pairs the
-- repeated occurrence with the earlier ones it clashes with.
--
-- Shadowing an outer binder stays a warning ('checkNameShadowing'); a
-- duplicate inside one group can only be a mistake, and the silent
-- freshening it used to get showed names the user never wrote (issue #321).
duplicateBinders :: Data a => a -> [(VarIdent, [VarIdent])]
duplicateBinders = foldData $ \x -> concat
  [ maybe [] termGroup (cast x)
  , maybe [] commandGroup (cast x)
  , maybe [] constructorGroup (cast x)
  ]
  where
    termGroup :: Rzk.Term -> [(VarIdent, [VarIdent])]
    termGroup = \case
      Rzk.Lambda _ params _       -> groupDuplicates (concatMap paramLeaves params)
      Rzk.ASCII_Lambda _ params _ -> groupDuplicates (concatMap paramLeaves params)
      _                           -> []

    commandGroup :: Rzk.Command -> [(VarIdent, [VarIdent])]
    commandGroup = \case
      Rzk.CommandDefine _ _ _ params _ _  -> groupDuplicates (concatMap paramLeaves params)
      Rzk.CommandPostulate _ _ _ params _ -> groupDuplicates (concatMap paramLeaves params)
      Rzk.CommandData _ _ _ params _ _    -> groupDuplicates (concatMap paramLeaves params)
      _                                   -> []

    constructorGroup :: Rzk.Constructor -> [(VarIdent, [VarIdent])]
    constructorGroup (Rzk.Constructor _ _ params _) =
      groupDuplicates (concatMap paramLeaves params)

    paramLeaves :: Rzk.Param -> [Rzk.VarIdent]
    paramLeaves = \case
      Rzk.ParamPattern _ pat                  -> patternLeaves pat
      Rzk.ParamPatternType _ pats _           -> concatMap patternLeaves pats
      Rzk.ParamPatternShape _ pats _ _        -> concatMap patternLeaves pats
      Rzk.ParamPatternModalType _ pats _ _    -> concatMap patternLeaves pats
      Rzk.ParamPatternModalShape _ pats _ _ _ -> concatMap patternLeaves pats

    patternLeaves :: Rzk.Pattern -> [Rzk.VarIdent]
    patternLeaves = \case
      Rzk.PatternUnit _ -> []
      Rzk.PatternVar _ v@(Rzk.VarIdent _ (Rzk.VarIdentToken t)) -> [ v | t /= "_" ]
      Rzk.PatternPair _ l r -> patternLeaves l <> patternLeaves r
      Rzk.PatternTuple _ a b cs -> concatMap patternLeaves (a : b : cs)

    -- positions differ between occurrences, so compare by spelling
    groupDuplicates = go []
      where
        go _ [] = []
        go seen (v : vs) =
          case [ e | e <- seen, sameSpelling e v ] of
            []      -> go (v : seen) vs
            earlier -> (varIdent v, map varIdent (reverse earlier)) : go (v : seen) vs
    sameSpelling (Rzk.VarIdent _ a) (Rzk.VarIdent _ b) = a == b

-- | Report a command's error and go on to the next one, with the command
-- itself contributing nothing to the scope.
--
-- This is the recovery for a command that cannot be stood in for: a
-- declaration whose /type/ does not check has no type to enter it at. The uses
-- of it below then report an undefined variable, which is noisier than the one
-- error but keeps the rest of the file's own errors and holes visible, which is
-- what a file being edited is wanted for.
skippingCommand
  :: Distinct n
  => TypeErrorInScopedContext
  -> Maybe FilePath -> Integer -> Integer -> [Rzk.Command]
  -> (forall l. (DExt n l, Distinct l)
        => [Decl l] -> [TypeErrorInScopedContext] -> TypeCheck l r)
  -> TypeCheck n r
skippingCommand err path i total more k =
  checkCommands path (i + 1) total more $ \decls errs -> k decls (err : errs)

-- | Run a check, handing back its error instead of propagating it.
--
-- What it recorded on the way is kept: the record lives in the state beneath
-- the error channel, so the holes the user wrote in a definition that fails are
-- still reported (see "Rzk.TypeCheck.Monad").
tryCheck :: TypeCheck n a -> TypeCheck n (Either TypeErrorInScopedContext a)
tryCheck action = (Right <$> action) `catchError` (pure . Left)

-- | Run a check with the location narrowed to where a surface term was written.
--
-- Descending through a judgement already narrows to the sub-term it is about
-- (@narrowLocation@ in "Rzk.TypeCheck.Monad"), but only a /node/ carries a
-- position: a variable is a leaf of the core syntax, with nowhere to put one.
-- So a check that starts from a surface term says where that term starts, and a
-- definition whose body is a bare variable is reported at the body rather than
-- at the declaration above it.
atSurface :: Rzk.HasPosition a => a -> TypeCheck n b -> TypeCheck n b
atSurface x = local $ \ctx ->
  ctx { ctxLocation = atRange (Rzk.hasPosition x) <$> ctxLocation ctx }

-- | Elaborate a surface term in the current top-level scope: a free identifier
-- resolves to the top-level entry it names.
elaborate :: forall n. Distinct n => Rzk.Term -> TypeCheck n (Term n)
elaborate term = do
  ctx <- ask
  let env :: Env n
      env name = case lookupNamed name ctx of
        Just v  -> Var v
        Nothing -> Hole (Just (markUnresolved name))
  pure (toTerm (ctxScope ctx) env term)

-- Check user syntax; generated inductive declarations are already excluded.
elaborateChecked :: Distinct n => Rzk.Term -> TypeCheck n (Term n)
elaborateChecked term = do
  core <- elaborate term
  atSurface term $ RSTT.recordSyntaxUses core
  pure core

-- | Is a surface identifier defined at the top level?
checkDefined :: Distinct n => VarIdent -> TypeCheck n (Foil.Name n)
checkDefined name = asks (lookupNamed name) >>= \case
  Just v  -> pure v
  Nothing -> issueTypeError (TypeErrorUndefined name)

splitSectionCommands
  :: Distinct n
  => Rzk.SectionName -> [Rzk.Command] -> TypeCheck n ([Rzk.Command], [Rzk.Command])
splitSectionCommands name [] =
  issueTypeError (TypeErrorOther $ "Section " <> Rzk.printTree name <> " is not closed with an #end")
splitSectionCommands name (Rzk.CommandSection _loc name' : moreCommands) = do
  (cs1, cs2) <- splitSectionCommands name' moreCommands
  (cs3, cs4) <- splitSectionCommands name cs2
  return (cs1 <> cs3, cs4)
splitSectionCommands name (Rzk.CommandSectionEnd _loc endName : moreCommands) = do
  when (Rzk.printTree name /= Rzk.printTree endName) $
    issueTypeError $ TypeErrorOther $
      "unexpected #end " <> Rzk.printTree endName <> ", expecting #end " <> Rzk.printTree name
  return ([], moreCommands)
splitSectionCommands name (command : moreCommands) = do
  (cs1, cs2) <- splitSectionCommands name moreCommands
  return (command : cs1, cs2)

-- * The module driver

-- | Check a module's commands, extending the scope with each definition.
--
-- The continuation runs in the /final/ scope, with the declarations the module
-- produced (sunk into it) and the errors found.
checkCommands
  :: forall n r. Distinct n
  => Maybe FilePath -> Integer -> Integer -> [Rzk.Command]
  -> (forall l. (DExt n l, Distinct l)
        => [Decl l] -> [TypeErrorInScopedContext] -> TypeCheck l r)
  -> TypeCheck n r
checkCommands path i total commands k = case commands of
  [] -> k [] []

  command@(Rzk.CommandUnsetOption _loc optionName) : more ->
    announce ("Unsetting option " <> optionName) $
      withCommand command k $
        unsetOption optionName $
          checkCommands path (i + 1) total more k

  command@(Rzk.CommandSetOption _loc optionName optionValue) : more ->
    announce ("Setting option " <> optionName <> " = " <> optionValue) $
      withCommand command k $
        setOption optionName optionValue $
          checkCommands path (i + 1) total more k

  command@(Rzk.CommandDefine _loc name (Rzk.DeclUsedVars _ vars) params ty term) : more ->
    announce (" Checking #define " <> Rzk.printTree name) $
      withCommand command k $ do
        -- Store the elaborated type and term unreduced, but memoise their WHNF on
        -- the top node. Reducing in place would discard or expose a variable
        -- occurrence, so the section unused/implicit-assumption checks (run over the
        -- stored type and value) would disagree with the term the user wrote;
        -- keeping the WHNF cached preserves the original one-shot reduction.
        typeResult <- tryCheck $ do
          used <- mapM (checkDefined . varIdentAt path) vars
          paramDecls <- concat <$> mapM paramToParamDecl params
          tyTerm <- elaborateChecked (addParamDecls paramDecls ty)
          ty' <- atSurface ty $ memoizeWHNF =<< typecheck tyTerm universeT
          pure (used, ty')
        case typeResult of
          Left typeError -> skippingCommand typeError path i total more k
          Right (used, ty') -> do
            -- The body is checked on its own, so that a definition whose type
            -- is fine but whose proof is not still enters the scope, as a
            -- postulate of that type. The rest of the file is then checked
            -- against it and its own errors and holes reported, instead of the
            -- run stopping at this one.
            result <- tryCheck $ do
              valTerm <- elaborateChecked (addParams params term)
              val' <- atSurface term $ memoizeWHNF =<< typecheck valTerm ty'
              -- A definition at type U must define a type: a body that is a
              -- universe kind would be a synonym smuggling the kind into
              -- every position that accepts U.
              whnfT ty' >>= \case
                UniverseT{} -> ensureTypeAtU "a definition at type U" val'
                _           -> pure ()
              pure val'
            let (mvalue, bodyErrors) = case result of
                  Right term'  -> (Just term', [])
                  Left bodyErr -> (Nothing, [bodyErr])
            withTopLevel (varIdentAt path name) ty' mvalue False used Nothing $ \binder decl -> do
              -- A definition with no proof term has no diagram to draw.
              termSVG <- case mvalue of
                Nothing -> pure Nothing
                Just _  -> asks ctxRenderBackend >>= \case
                  Just RenderSVG   -> renderTermSVG (Var (Foil.nameOf binder))
                  Just RenderLaTeX -> issueTypeError $
                    TypeErrorOther "\"latex\" rendering is not yet supported"
                  Nothing          -> pure Nothing
              maybe id trace termSVG $
                checkCommands path (i + 1) total more $ \decls errs ->
                  k (sinkDecl decl : decls) (bodyErrors <> errs)

  command@(Rzk.CommandData _loc name (Rzk.DeclUsedVars _ vars) params sort body) : more ->
    announce (" Checking #data " <> Rzk.printTree name) $
      withCommand command k $ do
        used <- mapM (checkDefined . varIdentAt path) vars
        sortIndices <- dataSortIndicesM sort
        let (cons, elims) = dataBodyParts body
        paramVars <- dataParamVarsM params
        paramDecls <- concat <$> mapM paramToParamDecl params
        consData <- mapM
          (dataConSurfaceM name paramVars paramDecls (length sortIndices)) cons
        withDataDecls path used name paramVars paramDecls sortIndices consData elims $ \decls ->
          checkCommands path (i + 1) total more $ \moreDecls errs ->
            k (sinkDecls decls <> moreDecls) errs

  command@(Rzk.CommandPostulate _loc name (Rzk.DeclUsedVars _ vars) params ty) : more ->
    announce (" Checking #postulate " <> Rzk.printTree name) $
      withCommand command k $ do
        typeResult <- tryCheck $ do
          used <- mapM (checkDefined . varIdentAt path) vars
          paramDecls <- concat <$> mapM paramToParamDecl params
          tyTerm <- elaborateChecked (addParamDecls paramDecls ty)
          ty' <- atSurface ty $ memoizeWHNF =<< typecheck tyTerm universeT
          pure (used, ty')
        case typeResult of
          Left typeError -> skippingCommand typeError path i total more k
          Right (used, ty') ->
            withTopLevel (varIdentAt path name) ty' Nothing False used Nothing $ \_binder decl ->
              checkCommands path (i + 1) total more $ \decls errs ->
                k (sinkDecl decl : decls) errs

  command@(Rzk.CommandAssume _loc names ty) : more ->
    announce (" Checking #assume "
        <> intercalate " " [ Rzk.printTree name | name <- names ]) $
      withCommand command k $ do
        typeResult <- tryCheck $ do
          tyTerm <- elaborateChecked ty
          atSurface ty $ typecheck tyTerm universeT
        case typeResult of
          Left typeError -> skippingCommand typeError path i total more k
          Right ty' ->
            assume (map (varIdentAt path) names) ty' $ \assumed ->
              checkCommands path (i + 1) total more $ \decls errs ->
                k (sinkDecls assumed <> decls) errs

  command@(Rzk.CommandCheck _loc term ty) : more ->
    announce (" Checking " <> Rzk.printTree term <> " : " <> Rzk.printTree ty) $
      withCommand command k $ do
        -- A #check declares nothing, so its failure costs the rest of the file
        -- nothing either.
        result <- tryCheck $ do
          tyTerm <- elaborateChecked ty
          ty' <- atSurface ty $ typecheck tyTerm universeT
          termTerm <- elaborateChecked term
          term' <- atSurface term $ typecheck termTerm ty'
          recordMetaPrefixUses "#check" ty' (Just term')
          RSTT.recordFragmentUses "#check" ty' (Just term') False
          _ <- recordSchematicDeclaration "#check" ty' (Just term')
          pure [termTerm, tyTerm]
        case result of
          Left err -> skippingCommand err path i total more k
          Right terms -> withCommandUses terms $ checkCommands path (i + 1) total more k

  Rzk.CommandCompute loc term : more ->
    checkCommands path i total (Rzk.CommandComputeWHNF loc term : more) k

  command@(Rzk.CommandComputeNF _loc term) : more ->
    announce (" Computing NF for " <> Rzk.printTree term) $
      withCommand command k $ do
        result <- tryCheck $ do
          raw <- atSurface term $ elaborateChecked term
          term' <- atSurface term $ infer raw
          ty' <- typeOfUncomputed term'
          recordMetaPrefixUses "#compute-nf" ty' (Just term')
          RSTT.recordFragmentUses "#compute-nf" ty' (Just term') False
          _ <- recordSchematicDeclaration "#compute-nf" ty' (Just term')
          shown <- nfT term' >>= ppInContext
          pure (raw, shown)
        case result of
          Left err -> skippingCommand err path i total more k
          Right (raw, shown) -> withCommandUses [raw] $ traceTypeCheck Normal ("  " <> shown) $
            checkCommands path (i + 1) total more k

  command@(Rzk.CommandComputeWHNF _loc term) : more ->
    announce (" Computing WHNF for " <> Rzk.printTree term) $
      withCommand command k $ do
        result <- tryCheck $ do
          raw <- atSurface term $ elaborateChecked term
          term' <- atSurface term $ infer raw
          ty' <- typeOfUncomputed term'
          recordMetaPrefixUses "#compute" ty' (Just term')
          RSTT.recordFragmentUses "#compute" ty' (Just term') False
          _ <- recordSchematicDeclaration "#compute" ty' (Just term')
          shown <- whnfT term' >>= ppInContext
          pure (raw, shown)
        case result of
          Left err -> skippingCommand err path i total more k
          Right (raw, shown) -> withCommandUses [raw] $ traceTypeCheck Normal ("  " <> shown) $
            checkCommands path (i + 1) total more k

  command@(Rzk.CommandSection _loc name) : more ->
    withCommand command k $ do
      (sectionCommands, more') <- splitSectionCommands name more
      withSection (Just name) i sectionCommands path total $ \sectionDecls sectionErrs ->
        if null sectionErrs
          then checkCommands path (i + countCommands sectionCommands) total more' $
            \decls errs -> k (sinkDecls sectionDecls <> decls) errs
          else k sectionDecls sectionErrs

  command@(Rzk.CommandSectionEnd _loc endName) : _more ->
    withCommand command k $
      issueTypeError $ TypeErrorOther $
        "unexpected #end " <> Rzk.printTree endName <> ", no section was declared!"
  where
    announce :: String -> TypeCheck n a -> TypeCheck n a
    announce what =
      traceTypeCheck Normal
        ("[ " <> show i <> " out of " <> show total <> " ]" <> what)

-- | Assume a list of names of the same type, each a top-level entry.
assume
  :: Distinct n
  => [VarIdent] -> TermT n
  -> (forall l. (DExt n l, Distinct l) => [Decl l] -> TypeCheck l r)
  -> TypeCheck n r
assume [] _ty k = k []
assume (name : names) ty k =
  withTopLevel name ty Nothing True [] Nothing $ \_binder decl ->
    assume names (Foil.sink ty) $ \decls ->
      k (sinkDecl decl : decls)

-- | Check the commands of a section, then close it.
withSection
  :: forall n r. Distinct n
  => Maybe Rzk.SectionName -> Integer -> [Rzk.Command] -> Maybe FilePath -> Integer
  -> (forall l. (DExt n l, Distinct l)
        => [Decl l] -> [TypeErrorInScopedContext] -> TypeCheck l r)
  -> TypeCheck n r
withSection name i sectionCommands path total k =
  startSection name $
    checkCommands path i total sectionCommands $ \_decls errs ->
      performing (ActionCloseSection name) $ do
        result <- (Right <$> endSection errs) `catchError` (return . Left)
        case result of
          Left err -> k [] (errs <> [err])
          Right (decls', errs', ctx') -> inContext ctx' (k decls' errs')

-- | Check one module.
checkModule
  :: forall n r. Distinct n
  => Maybe FilePath -> Rzk.Module
  -> (forall l. (DExt n l, Distinct l)
        => [Decl l] -> [TypeErrorInScopedContext] -> TypeCheck l r)
  -> TypeCheck n r
checkModule path (Rzk.Module _moduleLoc _lang commands) k =
  -- FIXME: use the module name? or an anonymous section?
  withSection Nothing 1 commands path (countCommands commands) k

checkModuleWithLocation
  :: Distinct n
  => (FilePath, Rzk.Module)
  -> (forall l. (DExt n l, Distinct l)
        => [Decl l] -> [TypeErrorInScopedContext] -> TypeCheck l r)
  -> TypeCheck n r
checkModuleWithLocation (path, module_) k =
  traceTypeCheck Normal ("Checking module from " <> path) $
    withLocation (fileLocation path) $
      checkModule (Just path) module_ k

-- | Check a list of modules, one after another, in a scope that grows as it goes.
--
-- Checking stops at the first module with an error, as it did before.
checkModules
  :: forall n r. Distinct n
  => [(FilePath, Rzk.Module)]
  -> (forall l. (DExt n l, Distinct l)
        => [(FilePath, [Decl l])] -> [TypeErrorInScopedContext] -> TypeCheck l r)
  -> TypeCheck n r
checkModules [] k = k [] []
checkModules (m@(path, _) : ms) k =
  checkModuleWithLocation m $ \decls errs ->
    case errs of
      _:_ -> k [(path, decls)] errs
      _ -> checkModules ms $ \rest errors ->
        k ((path, sinkDecls decls) : rest) errors

-- * The public entry points

-- | Check the modules, and package the result with the scope it was checked in.
-- The warnings are recorded during the run and are folded into the 'Checked'
-- package here.
checkedModules :: [(FilePath, Rzk.Module)] -> Context Foil.VoidS -> Either TypeErrorInScopedContext (Checked, [HoleInfo])
checkedModules modules ctx =
  package $ runTypeCheckWith ctx $
    checkModules modules $ \decls errs -> do
      ctx' <- ask
      pure (Checked ctx' decls errs [])
  where
    package (Left err, _) = Left err
    package (Right (Checked ctx' decls errs _), (holes, warnings)) =
      Right (Checked ctx' decls errs warnings, holes)

-- | Check the modules strictly: an unfilled hole is an error, and the first error
-- stops the run.
typecheckModules
  :: [(FilePath, Rzk.Module)] -> Either TypeErrorInScopedContext Checked
typecheckModules modules = do
  (checked@(Checked _ _ errs _), _holes) <- checkedModules modules emptyContext
  case errs of
    err : _ -> Left err
    []      -> Right checked

-- | Check the modules in lenient hole mode, returning the holes recorded (each
-- with its goal and local context). This is the structured goal/context query the
-- LSP and the game consume.
typecheckModulesWithHoles
  :: [(FilePath, Rzk.Module)]
  -> Either TypeErrorInScopedContext (Checked, [HoleInfo])
typecheckModulesWithHoles = typecheckModulesWithHolesAndLemmas []

-- | Like 'typecheckModulesWithHoles', but additionally offers the given named
-- top-level definitions as hole candidates (each applied to holes when its type
-- fits the goal, and never below its meta prefix — an unsaturated schema is not
-- a suggestion, see "Rzk.TypeCheck.MetaPrefix"). The game passes a level's
-- allow-list of relevant lemmas so they surface as moves; an empty list
-- reproduces 'typecheckModulesWithHoles'.
typecheckModulesWithHolesAndLemmas
  :: [VarIdent]
  -> [(FilePath, Rzk.Module)]
  -> Either TypeErrorInScopedContext (Checked, [HoleInfo])
typecheckModulesWithHolesAndLemmas lemmas modules =
  checkedModules modules (withHintLemmas lemmas (allowHoles emptyContext))

-- * What a consumer sees

-- | A declaration, rendered: no scope index, and nothing to re-elaborate.
--
-- This is what the LSP shows — a name, a type, a location — and it is all it needs.
-- The elaborated terms stay inside the 'Checked' package, which is what a /resume/
-- needs.
data DeclView = DeclView
  { declViewName         :: VarIdent
  , declViewType         :: Rendered
  , declViewIsAssumption :: Bool
  , declViewLocation     :: Maybe LocationInfo
  , declViewKind         :: DeclKind
  } deriving (Eq, Show)

-- | What kind of declaration a 'DeclView' renders: a plain definition, a
-- postulate, or one of the products of a @#data@ (the symbol providers group
-- constructors under their type and keep the generated eliminators out of
-- the outline; the semantic tokens highlight postulates distinctly).
data DeclKind
  = DeclKindDefine
  | DeclKindPostulate          -- ^ a @#postulate@ or @#assume@: declared, but not proven
  | DeclKindData
  | DeclKindDataCon VarIdent   -- ^ a constructor of the named type
  | DeclKindDataElim VarIdent  -- ^ a generated eliminator of the named type
  deriving (Eq, Show)

-- | The declarations of a checked run, rendered, grouped by the file they came
-- from.
declViews :: Checked -> [(FilePath, [DeclView])]
declViews (Checked ctx decls _errs _warnings) = map (fmap (map view)) decls
  where
    naming = namingOfContext ctx
    -- The type formers carry no role themselves; they are the names the
    -- constructor and eliminator roles point at.
    formerIds =
      [ Foil.nameId (dataRoleDataType role)
      | d <- concatMap snd decls
      , Just role <- [varDataRole (lookupVarInfo (declNameOf d) ctx)] ]
    parentNameOf p = case binderName (varOrig (lookupVarInfo p ctx)) of
      Just x  -> x
      Nothing -> "_"
    kindOf d = case varDataRole (lookupVarInfo (declNameOf d) ctx) of
      Just (DataRole parent _ DataConKind{})  -> DeclKindDataCon (parentNameOf parent)
      Just (DataRole parent _ DataElimKind{}) -> DeclKindDataElim (parentNameOf parent)
      Nothing
        | Foil.nameId (declNameOf d) `elem` formerIds -> DeclKindData
        -- A declaration with no value is an axiom, whether written as a
        -- @#postulate@ or an @#assume@ (in practice both are used for
        -- axioms such as function extensionality).
        | Nothing <- declValue d -> DeclKindPostulate
        | otherwise -> DeclKindDefine
    view decl = DeclView
      { declViewName = declName decl
      , declViewType = renderTerm naming (untyped (declType decl))
      , declViewIsAssumption = declIsAssumption decl
      , declViewLocation = declLocation decl
      , declViewKind = kindOf decl
      }

-- | Continue checking from a prefix that has already been checked.
--
-- This is the incremental path: the cached context /is/ the elaborated prefix, so
-- nothing is replayed and nothing is re-elaborated.
recheckFrom
  :: Checked
  -> [(FilePath, Rzk.Module)]
  -> Either TypeErrorInScopedContext (Checked, [HoleInfo])
recheckFrom (Checked ctx decls _errs _warnings) modules =
  package $ runTypeCheckWith ctx $
    checkModules modules $ \newDecls errs -> do
      ctx' <- ask
      pure (Checked ctx' (sinkDeclGroups decls <> newDecls) errs [])
  where
    -- Only this run's warnings: like the errors, the prefix's warnings were
    -- already reported when the prefix was checked.
    package (Left err, _) = Left err
    package (Right (Checked ctx' decls' errs _), (holes, warnings)) =
      Right (Checked ctx' decls' errs warnings, holes)

-- | The errors of a checked run.
checkedErrors :: Checked -> [TypeErrorInScopedContext]
checkedErrors (Checked _ _ errs _) = errs

-- | The warnings of a checked run.
checkedWarnings :: Checked -> [CheckWarning]
checkedWarnings (Checked _ _ _ warnings) = warnings

-- | Nothing checked yet: the empty context, and no declarations.
emptyChecked :: Checked
emptyChecked = Checked emptyContext [] [] []

-- | Nothing checked yet, in lenient hole mode: what an editor resumes from.
--
-- A hole is work in progress there, to be reported with its goal and context
-- rather than as an error (see 'allowHoles'). 'recheckFrom' continues in the
-- context it is given, so the mode has to be set on the empty one it starts
-- with: resuming from 'emptyChecked' made every hole a @TypeErrorUnsolvedHole@
-- and stopped the file at the first one.
emptyCheckedWithHoles :: Checked
emptyCheckedWithHoles = Checked (allowHoles emptyContext) [] [] []
