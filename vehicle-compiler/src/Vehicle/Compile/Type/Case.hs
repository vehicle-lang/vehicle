-- | Checking the alternatives of the case expressions in a declaration once it
-- has been type-checked, i.e. once the type of each scrutinee is known.
module Vehicle.Compile.Type.Case
  ( checkCaseExpressions,
  )
where

import Control.Monad (foldM, unless, when)
import Control.Monad.Except (MonadError (..))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Void (Void)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Core (CaseExpressionError (..), TypingError (..))
import Vehicle.Compile.Type.Meta.Substitution (deepForceWithUnsolvedMetas, forceThunkWithUnsolvedMetas)
import Vehicle.Compile.Type.Monad.Class (MonadTypeChecker)
import Vehicle.Data.Builtin.Core.StdlibTypeClassOp
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Data.Builtin.Standard.Normalise ()
import Vehicle.Data.Code.ForcedValue (ForcedValueWithMetas, GenericThunk (..), emptyBoundEnv)
import Vehicle.Data.Code.Interface (pattern IIndexLiteral, pattern INatLiteral)
import Vehicle.Data.Variable.Bound.Context.Name (prettyFriendlyInCtx, runFreshNameBoundContextT)
import Vehicle.Data.Variable.Bound.Context.Name.Class (MonadNameContext (..), isClosed)
import Vehicle.Data.Variable.Bound.Context.Name.Core (emptyNamedCtx)
import Vehicle.Data.Variable.Free.Context (MonadFreeContext (..))
import Vehicle.Libraries.Stdlib (isFiniteIdent)

type MonadCase m = (MonadTypeChecker Builtin m, MonadNameContext m)

-- | Checks that the alternatives of every case expression in the declaration
-- are valid, i.e. that:
--
--   * the type of the scrutinee has a known number of values,
--   * every pattern is a constructor of that type,
--   * no constructor is matched by more than one pattern,
--   * a wildcard is only used as the last alternative, and only if some
--     constructor would otherwise not be matched,
--   * every constructor is matched.
--
-- Each pattern is replaced by its normal form (e.g. the constructor of an enum
-- by the corresponding `EnumTensorLiteral`), so that afterwards the patterns of a
-- case expression are always distinct constructor values.
checkCaseExpressions :: (MonadTypeChecker Builtin m) => CheckingDecl Builtin -> m (CheckingDecl Builtin)
checkCaseExpressions =
  runFreshNameBoundContextT . traverse (traverseBuiltinsUnderBindersM addNameToContext checkBuiltin)
  where
    checkBuiltin p b args = case b of
      BuiltinFunction (Case patterns) -> checkCase p patterns args
      _ -> return $ normAppList (Builtin p b) args

--------------------------------------------------------------------------------
-- Case expressions

-- | An application of the `Case` builtin, with its arguments split up
-- according to their roles (see the documentation of `Case`).
data CaseExpr = CaseExpr
  { caseProvenance :: Provenance,
    casePatterns :: [CasePattern],
    -- | The type `t` of the scrutinee.
    scrutineeTypeArg :: CheckingArg Builtin,
    -- | The number `n` of values of the type of the scrutinee.
    sizeArg :: CheckingArg Builtin,
    -- | The `IsFinite t n` instance.
    isFiniteInstanceArg :: CheckingArg Builtin,
    -- | The type of the result.
    resultTypeArg :: CheckingArg Builtin,
    scrutineeArg :: CheckingArg Builtin,
    alternatives :: [Alternative]
  }

-- | An alternative of a case expression, i.e. its pattern and its body.
data Alternative = Alternative AlternativePattern (CheckingArg Builtin)

data AlternativePattern
  = -- | A wildcard, along with its location.
    WildcardPattern Provenance
  | -- | A pattern that should be a constructor of the type of the scrutinee.
    ConstructorPattern (CheckingArg Builtin)

-- | Checks the alternatives of the case expression, and then replaces each
-- pattern by its normal form, i.e. a constructor value.
checkCase :: (MonadCase m) => Provenance -> [CasePattern] -> [CheckingArg Builtin] -> m (CheckingExpr Builtin)
checkCase p patterns args = do
  let caseExpr = decomposeCase p patterns args
  size <- getScrutineeTypeSize caseExpr
  matched <- checkAlternatives caseExpr size
  checkExhaustive caseExpr size matched
  recomposeCase <$> normalisePatterns caseExpr

decomposeCase :: Provenance -> [CasePattern] -> [CheckingArg Builtin] -> CaseExpr
decomposeCase p patterns = \case
  tArg : nArg : instArg : rArg : scrutinee : altArgs ->
    CaseExpr p patterns tArg nArg instArg rArg scrutinee (splitAlternatives altArgs)
  args -> developerError $ "Malformed" <+> quotePretty (Case patterns) <+> "with" <+> pretty (length args) <+> "arguments"
  where
    splitAlternatives = go patterns
      where
        go = \cases
          [] [] -> []
          (CasePatternWildcard wp : ps) (body : args) -> Alternative (WildcardPattern wp) body : go ps args
          (CasePatternExpr : ps) (pat : body : args) -> Alternative (ConstructorPattern pat) body : go ps args
          ps args -> developerError $ "Mismatched patterns and arguments of case:" <+> pretty (length ps) <+> pretty (length args)

recomposeCase :: CaseExpr -> CheckingExpr Builtin
recomposeCase CaseExpr {..} = do
  let altArgs = concatMap alternativeArgs alternatives
  let args = scrutineeTypeArg : sizeArg : isFiniteInstanceArg : resultTypeArg : scrutineeArg : altArgs
  normAppList (Builtin caseProvenance (BuiltinFunction (Case casePatterns))) args
  where
    alternativeArgs (Alternative pat body) = case pat of
      WildcardPattern {} -> [body]
      ConstructorPattern patArg -> [patArg, body]

-- | Applies the method of the `IsFinite` instance of the type of the
-- scrutinee to the argument.
applyIsFiniteMethod :: CaseExpr -> StdlibTypeClassOp -> CheckingExpr Builtin -> CheckingExpr Builtin
applyIsFiniteMethod CaseExpr {..} op x = do
  let p = caseProvenance
  let isFiniteType = normAppList (FreeVar p isFiniteIdent) [explicit (argExpr scrutineeTypeArg), explicit (argExpr sizeArg)]
  let field = FieldName p (stdlibTypeClassOpName op)
  normAppList (RecordProj p isFiniteType (argExpr isFiniteInstanceArg) field) [explicit x]

--------------------------------------------------------------------------------
-- Checks

-- | The number of values of the type of the scrutinee, which must be a
-- constant.
getScrutineeTypeSize :: (MonadCase m) => CaseExpr -> m Int
getScrutineeTypeSize CaseExpr {..} = do
  let n = argExpr sizeArg
  closed <- isClosed n
  value <- if closed then Just <$> forceClosed n else return Nothing
  case value of
    Just (INatLiteral size) -> return size
    _ -> do
      typeDoc <- prettyFriendlyInCtx (argExpr scrutineeTypeArg)
      throwError $ InvalidCaseExpression (provenanceOf scrutineeArg) (CaseOnTypeOfUnknownSize typeDoc)

-- | Checks each of the alternatives in turn, returning the indices of the
-- constructors that are matched by their patterns.
checkAlternatives :: (MonadCase m) => CaseExpr -> Int -> m (Set Int)
checkAlternatives caseExpr size =
  foldM checkAlternative mempty (zip [1 ..] (alternatives caseExpr))
  where
    isLast altNo = altNo == length (alternatives caseExpr)

    checkAlternative matched (altNo :: Int, Alternative pat _body) = case pat of
      WildcardPattern p -> do
        unless (isLast altNo) $
          throwError $
            InvalidCaseExpression p CaseWildcardNotLast
        when (Set.size matched == size) $
          throwError $
            InvalidCaseExpression p CaseUnreachableWildcard
        return matched
      ConstructorPattern patArg -> do
        let patExpr = argExpr patArg
        index <- getConstructorIndex caseExpr patExpr
        when (index `Set.member` matched) $ do
          patDoc <- prettyFriendlyInCtx patExpr
          throwError $ InvalidCaseExpression (patternProvenance patExpr) (CaseRedundantPattern patDoc)
        return (Set.insert index matched)

-- | Checks that every constructor is matched, either by a pattern or by a
-- wildcard.
checkExhaustive :: (MonadCase m) => CaseExpr -> Int -> Set Int -> m ()
checkExhaustive caseExpr@CaseExpr {..} size matched = do
  let hasWildcard = not (null [() | CasePatternWildcard {} <- casePatterns])
  let unmatched = [i | i <- [0 .. size - 1], i `Set.notMember` matched]
  case unmatched of
    i : is | not hasWildcard -> do
      missing <- traverse prettyConstructor (i :| is)
      throwError $ InvalidCaseExpression caseProvenance (CaseNonExhaustive missing)
    _ -> return ()
  where
    prettyConstructor :: (MonadCase m) => Int -> m (Doc Void)
    prettyConstructor i = do
      let index = IIndexLiteral i (INatLiteral size)
      prettyFriendlyInCtx =<< evalClosed (applyIsFiniteMethod caseExpr FromIndexTC index)

-- | The index of the constructor that the pattern refers to, according to the
-- `IsFinite` instance of the type of the scrutinee.
getConstructorIndex :: (MonadCase m) => CaseExpr -> CheckingExpr Builtin -> m Int
getConstructorIndex caseExpr pat = do
  isConstructor <- isConstructorPattern pat
  value <-
    if isConstructor
      then Just <$> forceClosed (applyIsFiniteMethod caseExpr ToIndexTC pat)
      else return Nothing
  case value of
    Just (IIndexLiteral index _) -> return index
    _ -> do
      patDoc <- prettyFriendlyInCtx pat
      typeDoc <- prettyFriendlyInCtx (argExpr (scrutineeTypeArg caseExpr))
      throwError $ InvalidCaseExpression (patternProvenance pat) (CasePatternNotConstructor patDoc typeDoc)

-- | Whether the pattern may be a constructor. Names must refer to the
-- constructors of enums (rather than to arbitrary constants), and literals
-- must not refer to variables.
isConstructorPattern :: (MonadCase m) => CheckingExpr Builtin -> m Bool
isConstructorPattern = \case
  FreeVar _ ident -> isEnumConstructorDecl <$> getDeclEntry (Proxy @Builtin) ident
  pat -> isClosed pat

-- | The location of the pattern. The implicit arguments inserted by the type
-- checker (e.g. into the cast of a number literal) have no location, and so
-- for an application the location of its head is used.
patternProvenance :: CheckingExpr Builtin -> Provenance
patternProvenance = \case
  App fun _ -> provenanceOf fun
  pat -> provenanceOf pat

--------------------------------------------------------------------------------
-- Normalisation

-- | Replaces each pattern with its normal form, e.g. the constructor `Red` of
-- an enum by the corresponding `EnumTensorLiteral`.
normalisePatterns :: (MonadCase m) => CaseExpr -> m CaseExpr
normalisePatterns caseExpr = do
  alternatives' <- traverse normaliseAlternative (alternatives caseExpr)
  return caseExpr {alternatives = alternatives'}
  where
    normaliseAlternative alt@(Alternative pat body) = case pat of
      WildcardPattern {} -> return alt
      ConstructorPattern patArg -> do
        patExpr' <- evalClosed (argExpr patArg)
        return $ Alternative (ConstructorPattern patArg {argExpr = patExpr'}) body

-- | The normal form of the closed expression. The builtins are evaluated,
-- unlike when normalising after type-checking (see `TypedEvalScheme`), and
-- there are no meta-variables as they have been substituted.
evalClosed :: (MonadCase m) => CheckingExpr Builtin -> m (CheckingExpr Builtin)
evalClosed e = fst <$> deepForceWithUnsolvedMetas emptyNamedCtx (Unforced emptyBoundEnv e)

-- | The weak head normal form of the closed expression (see `evalClosed`).
forceClosed :: (MonadCase m) => CheckingExpr Builtin -> m (ForcedValueWithMetas Builtin)
forceClosed e = forceThunkWithUnsolvedMetas emptyNamedCtx (Unforced emptyBoundEnv e)
