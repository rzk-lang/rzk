{-# LANGUAGE DataKinds      #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RankNTypes     #-}
-- | The checker's monad: a reader of the context and a state of what the
-- run records (holes and warnings), with errors raised in their context.
-- The context keeps the diagnostics: the stack of judgements and the
-- location narrowed to the term a judgement is about.
module Rzk.Check.Monad
  ( Check
  , CheckLog (..)
  , emptyCheckLog
  , runCheck
  , runCheckWithBinderTypes
  , askContext
  , askScope
  , inContext
  , localContext
  , failWith
  , rethrow
  , attempt
  , performing
  , beginCommand
  , inspectionStep
  , commandIssues
  , requireIndependent
  , unknownShapeInputs
  , shapeInputs
  , recordIssue
  , recordWarning
  , recordHint
  , recordHole
  , recordBinderTypes
    -- * Helpers
  , asksContext
  , withLocation
  , withOptions
  , issueTypeError
  , underTope
  , withVarianceM
  ) where

import           Control.Monad.Foil       (Distinct, Scope)
import           Debug.Trace              (trace)

import           Language.Rzk.Foil.Names  (VarIdent)
import           Rzk.Check.Context
import           Rzk.Check.Error
import           Rzk.Check.Syntax
import           Rzk.Check.Topes
import           Rzk.TypeCheck.BinderTypes (BinderTypeView)

-- | The checker's monad.
newtype Check n a = Check
  { unCheck :: ContextWithScope n -> CheckLog -> (Either ErrorInContext a, CheckLog) }

instance Functor (Check n) where
  fmap f (Check m) = Check $ \ctx l -> case m ctx l of
    (Left e, l')  -> (Left e, l')
    (Right a, l') -> (Right (f a), l')
  {-# INLINE fmap #-}

instance Applicative (Check n) where
  pure a = Check $ \_ l -> (Right a, l)
  {-# INLINE pure #-}
  Check mf <*> Check ma = Check $ \ctx l -> case mf ctx l of
    (Left e, l')  -> (Left e, l')
    (Right f, l') -> case ma ctx l' of
      (Left e, l'')  -> (Left e, l'')
      (Right a, l'') -> (Right (f a), l'')
  {-# INLINE (<*>) #-}

instance Monad (Check n) where
  Check m >>= k = Check $ \ctx l -> case m ctx l of
    (Left e, l')  -> (Left e, l')
    (Right a, l') -> unCheck (k a) ctx l'
  {-# INLINE (>>=) #-}

-- | What a run records: the holes, warnings, and hints it found, newest first.
data CheckLog = CheckLog
  { logSteps :: !Int
  , logShapeInputs :: Maybe [ShapeInput]
  , logIssues :: [(FragmentIssue, String)]
  , logHoles    :: [HoleInfo]
  , logWarnings :: [Warning]
  , logHints    :: [Hint]
  , logBinderTypes :: Maybe [(VarIdent, BinderTypeView)]
  }

emptyCheckLog :: CheckLog
emptyCheckLog = CheckLog 0 (Just []) [] [] [] [] Nothing

runCheck :: ContextWithScope n -> Check n a -> (Either ErrorInContext a, CheckLog)
runCheck ctx (Check m) = m ctx emptyCheckLog

runCheckWithBinderTypes :: ContextWithScope n -> Check n a -> (Either ErrorInContext a, CheckLog)
runCheckWithBinderTypes ctx (Check m) = m ctx emptyCheckLog { logBinderTypes = Just [] }

-- | The depth of nested judgements at which checking gives up: the cap
-- catches a non-terminating search.
maxDepth :: Int
maxDepth = 1000

askContext :: Check n (Context n)
askContext = Check $ \(ContextWithScope _ ctx) l -> (Right ctx, l)
{-# INLINE askContext #-}

-- | The scope at which the current context is used.
askScope :: Check n (Scope n)
askScope = Check $ \(ContextWithScope scope _) l -> (Right scope, l)
{-# INLINE askScope #-}

-- | Run a judgement in another scope's context.
inContext :: ContextWithScope l -> Check l a -> Check n a
inContext ctx (Check m) = Check $ \_ l -> m ctx l
{-# INLINE inContext #-}

localContext :: (Context n -> Context n) -> Check n a -> Check n a
localContext f (Check m) = Check $ \(ContextWithScope scope ctx) l ->
  m (ContextWithScope scope (f ctx)) l
{-# INLINE localContext #-}

-- | Raise an error, in the current context.
failWith :: Distinct n => TypeError n -> Check n a
failWith err = Check $ \ctx l -> (Left (ErrorInContext ctx err), l)
{-# INLINE failWith #-}

rethrow :: ErrorInContext -> Check n a
rethrow err = Check $ \_ l -> (Left err, l)

-- | Run a judgement for its outcome, keeping what it recorded.
attempt :: Check n a -> Check n (Either ErrorInContext a)
attempt (Check m) = Check $ \ctx l -> case m ctx l of
  (Left e, l')  -> (Right (Left e), l')
  (Right a, l') -> (Right (Right a), l')
{-# INLINE attempt #-}

-- | Run a judgement as an action on the stack, with the location narrowed
-- to the term it is about.
performing :: Distinct n => Action n -> Check n a -> Check n a
performing action (Check m) = Check $ \ctxWithScope@(ContextWithScope scope ctx) l ->
  let diag = ctxDiag ctx
      depth = diagDepth diag
      ctx' = ctx
        { ctxDiag = Diag (action : diagActions diag) (depth + 1)
        , ctxLocation = narrowLocation action (ctxLocation ctx)
        }
  in if depth >= maxDepth
       then (Left (ErrorInContext ctxWithScope (TypeErrorOther "maximum depth reached")), l)
       else if optVerbosity (ctxOptions ctx) <= Debug
         then trace (unlines (map (replicate (2 * depth) ' ' <>) (lines (ppAction scope ctx action))))
              (m (ContextWithScope scope ctx') l)
         else m (ContextWithScope scope ctx') l
{-# INLINE performing #-}

-- | Share one work limit across all inspections and branches of a command.
beginCommand :: Check n ()
beginCommand = Check $ \_ l -> (Right (), l { logSteps = 0, logIssues = [], logShapeInputs = Just [] })

inspectionStep :: Distinct n => Check n ()
inspectionStep = Check $ \ctx l ->
  if logSteps l >= 16384
    then (Left (ErrorInContext ctx (TypeErrorOther "fragment inspection limit reached")), l)
    else (Right (), l { logSteps = logSteps l + 1 })

-- Repeated uses of the same parameter impose a single requirement.
requireIndependent :: ShapeInput -> Check n ()
requireIndependent slot = Check $ \_ l ->
  let add inputs = if slot `elem` inputs then inputs else slot : inputs
  in (Right (), l { logShapeInputs = add <$> logShapeInputs l })

unknownShapeInputs :: Check n ()
unknownShapeInputs = Check $ \_ l -> (Right (), l { logShapeInputs = Nothing })

shapeInputs :: Check n (Maybe [ShapeInput])
shapeInputs = Check $ \_ l -> (Right (logShapeInputs l), l)

commandIssues :: Check n [FragmentIssue]
commandIssues = Check $ \_ l -> (Right (map fst (logIssues l)), l)

recordIssue :: FragmentIssue -> String -> Check n ()
recordIssue issue msg = Check $ \(ContextWithScope _ ctx) l ->
  let warning = FragmentWarning issue msg (ctxLocation ctx)
      issues = logIssues l
      repeated = case issue of
        FreeStandingRestrictionWarning -> (issue, msg) `elem` issues
        _ -> issue `elem` map fst issues && issue `elem`
          [RSTTShapeDependencyWarning, RSTTInductiveWarning, RSTTIncompleteWarning]
      warnings = logWarnings l
  in (Right (), if repeated then l else l
        { logIssues = (issue, msg) : issues
        , logWarnings = if warning `elem` warnings then warnings else warning : warnings })

-- | Record a warning, rendered from the context, once.
recordWarning :: (Context n -> Warning) -> Check n ()
recordWarning render = Check $ \(ContextWithScope _ ctx) l ->
  let w = render ctx
  in (Right (), if w `elem` logWarnings l then l else l { logWarnings = w : logWarnings l })
{-# INLINE recordWarning #-}

-- | Record a hint, rendered from the context, once.
recordHint :: (Context n -> Hint) -> Check n ()
recordHint render = Check $ \(ContextWithScope _ ctx) l ->
  let hint = render ctx
  in (Right (), if hint `elem` logHints l then l else l { logHints = hint : logHints l })
{-# INLINE recordHint #-}

-- | Record a hole, rendered from the context.
recordHole :: (Scope n -> Context n -> HoleInfo) -> Check n ()
recordHole render = Check $ \(ContextWithScope scope ctx) l ->
  (Right (), l { logHoles = render scope ctx : logHoles l })
{-# INLINE recordHole #-}

-- | Collect rendered binder types during an editor check.
recordBinderTypes :: (Scope n -> Context n -> [(VarIdent, BinderTypeView)]) -> Check n ()
recordBinderTypes render = Check $ \(ContextWithScope scope ctx) l ->
  case logBinderTypes l of
    Nothing -> (Right (), l)
    Just types -> (Right (), l { logBinderTypes = Just (render scope ctx <> types) })
{-# INLINE recordBinderTypes #-}

-- | Point the location at the sub-term an action is about, when the
-- action's term carries a position.
narrowLocation :: Action n -> Maybe LocationInfo -> Maybe LocationInfo
narrowLocation action loc = case action of
  ActionCheck term _ | Just pos <- positionOfRaw term -> atPosition pos <$> loc
  ActionInfer term   | Just pos <- positionOfRaw term -> atPosition pos <$> loc
  _ -> loc

-- * Helpers

asksContext :: (Context n -> a) -> Check n a
asksContext f = f <$> askContext
{-# INLINE asksContext #-}

withLocation :: LocationInfo -> Check n a -> Check n a
withLocation loc = localContext $ \ctx -> ctx { ctxLocation = Just loc }

withOptions :: (Options -> Options) -> Check n a -> Check n a
withOptions f = localContext $ \ctx -> ctx { ctxOptions = f (ctxOptions ctx) }

issueTypeError :: Distinct n => TypeError n -> Check n a
issueTypeError = failWith
{-# INLINE issueTypeError #-}

-- | Run a judgement with a tope assumed.
underTope :: Tope n -> Check n a -> Check n a
underTope tope = localContext $ \ctx -> ctx { ctxTopes = assume tope (ctxTopes ctx) }
{-# INLINE underTope #-}

withVarianceM :: Variance -> Check n a -> Check n a
withVarianceM v = localContext (withVariance v)
{-# INLINE withVarianceM #-}
