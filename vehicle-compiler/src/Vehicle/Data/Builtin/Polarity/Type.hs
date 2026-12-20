{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Polarity.Type
  ( typePolarityBuiltin,
    isPolarityBuiltinConstructor,
  )
where

import Data.Proxy (Proxy (..))
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Constraint.UnificationSolver (createFreshUnificationConstraint)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.System
import Vehicle.Data.Builtin.Core
import Vehicle.Data.Builtin.Interface.InputOutputInsertion
import Vehicle.Data.Builtin.Interface.Type (TypableBuiltin (..))
import Vehicle.Data.Builtin.Polarity
import Vehicle.Data.Builtin.Polarity.Solver (solvePolarityConstraint)
import Vehicle.Data.Builtin.Standard (Builtin (..))
import Vehicle.Data.Code.DSL (iterate)
import Vehicle.Data.DSL
import Vehicle.Data.Variable.Free.Context (MonadFreeContext (..))
import Prelude hiding (iterate, pi)

--------------------------------------------------------------------------------
-- Typing
--------------------------------------------------------------------------------

instance TypableBuiltin PolarityBuiltin where
  typeBuiltin p b = return (fromDSL p $ typePolarityBuiltin b)
  useDependentMetas _ = False
  isConstructor = isPolarityBuiltinConstructor
  isCastConstraint _ = False

isPolarityBuiltinConstructor :: PolarityBuiltin -> Bool
isPolarityBuiltinConstructor = \case
  PolarityConstructor {} -> True
  PolarityFunction {} -> False
  Polarity {} -> True
  PolarityRelation {} -> True

-- | Return the type of the provided builtin.
typePolarityBuiltin :: PolarityBuiltin -> PolarityDSLExpr
typePolarityBuiltin = \case
  PolarityConstructor c -> typeOfConstructor c
  PolarityFunction f -> typeOfBuiltinFunction f
  Polarity {} -> tPol
  PolarityRelation r -> typeOfPolarityRelation r

typeOfBuiltinFunction :: BuiltinFunction -> PolarityDSLExpr
typeOfBuiltinFunction = \case
  -- Boolean operations
  Not {} -> typeOfOp1 negPolarity
  Implies -> typeOfOp2 impliesPolarity
  And {} -> typeOfOp2 maxPolarity
  Or {} -> typeOfOp2 maxPolarity
  ReduceAndTensor -> forAllPolarities $ \p -> p ~> p
  ReduceOrTensor -> forAllPolarities $ \p -> p ~> p
  QuantifyRatTensor q _ -> typeOfQuantifier q
  QuantifyRecord q -> typeOfQuantifier q
  QuantifyFiniteTensor {} -> typeOfQuantifyFiniteTensor
  If -> typeOfIf
  -- Comparisons
  CompareNat {} -> typeOfOp2 maxPolarity
  CompareIndex {} -> typeOfOp2 maxPolarity
  CompareRatTensor {} -> typeOfOp2 maxPolarity
  -- Arithmetic operations
  Add {} -> typeOfUnquantifiedOp2
  Mul {} -> typeOfUnquantifiedOp2
  Neg {} -> typeOfUnquantifiedOp1
  Sub {} -> typeOfUnquantifiedOp2
  Div {} -> typeOfUnquantifiedOp2
  Min {} -> typeOfUnquantifiedOp2
  Max {} -> typeOfUnquantifiedOp2
  Pow {} -> typeOfUnquantifiedOp2
  Log {} -> typeOfUnquantifiedOp1
  Exp {} -> typeOfUnquantifiedOp1
  ReduceAddRatTensor -> typeOfUnquantifiedOp1
  ReduceMulRatTensor -> typeOfUnquantifiedOp1
  ReduceMinRatTensor -> typeOfUnquantifiedOp1
  ReduceMaxRatTensor -> typeOfUnquantifiedOp1
  -- Container functions
  FoldList -> typeOfFold
  MapList -> typeOfMap
  MapTensor -> typeOfMap
  ReverseList -> forAllPolarities $ \pol -> pol ~> pol
  AppendList -> typeOfOp2 maxPolarity
  AtVector -> typeOfAt
  AtTensor -> typeOfAt
  StackTensor -> typeOfStack
  ConstTensor -> forAllPolarities $ \pol -> pol ~> unquantified ~> pol
  ForeachTensor -> typeOfForeach
  ForeachVector -> typeOfForeach
  Iterate -> typeOfIterate
  Transpose -> forAllPolarities $ \pol -> pol ~> pol
  SearchRatTensor {} -> developerError "SearchRatTensor should not appear in polarity typing"
  WhereTensor {} -> developerError "WhereTensor should not appear in polarity typing"
  Case {} -> developerError "Case expressions are not yet supported after type checking"
  EnumToIndex {} -> forAllPolarities $ \pol -> pol ~> pol
  EnumFromIndex {} -> forAllPolarities $ \pol -> pol ~> pol

typeOfConstructor :: BuiltinConstructor -> PolarityDSLExpr
typeOfConstructor = \case
  -- Interesting
  Nil -> typeOfNil
  Cons -> typeOfCons
  -- Uninteresting
  UnitLiteral {} -> unquantified
  IndexTensorLiteral {} -> unquantified
  NatLiteral {} -> unquantified
  VectorLiteral {} -> typeOfVectorLiteral
  NatTensorLiteral {} -> unquantified
  BoolTensorLiteral {} -> unquantified
  RatTensorLiteral {} -> unquantified
  EnumTensorLiteral {} -> unquantified

typeOfPolarityRelation :: PolarityRelation -> PolarityDSLExpr
typeOfPolarityRelation = \case
  NegPolarity -> tPol ~> tPol ~> type0
  ImpliesPolarity -> tPol ~> tPol ~> tPol ~> type0
  IfPolarity -> tPol ~> tPol ~> tPol ~> tPol ~> type0
  MaxPolarity -> tPol ~> tPol ~> tPol ~> type0
  AddPolarity {} -> tPol ~> tPol ~> type0
  QuantifierPolarity {} -> (tPol ~> tPol) ~> tPol ~> type0
  FunctionPolarity {} -> tPol ~> tPol ~> type0

typeOfOp1 ::
  (PolarityDSLExpr -> PolarityDSLExpr -> PolarityDSLExpr) ->
  PolarityDSLExpr
typeOfOp1 constraint =
  forAllPolarityPairs $ \p1 p2 ->
    constraint p1 p2 .~~~> p1 ~> p2

typeOfOp2 ::
  (PolarityDSLExpr -> PolarityDSLExpr -> PolarityDSLExpr -> PolarityDSLExpr) ->
  PolarityDSLExpr
typeOfOp2 constraint =
  forAllPolarityTriples $ \l1 l2 l3 ->
    constraint l1 l2 l3 .~~~> l1 ~> l2 ~> l3

typeOfUnquantifiedOp1 :: PolarityDSLExpr
typeOfUnquantifiedOp1 = unquantified ~> unquantified

typeOfUnquantifiedOp2 :: PolarityDSLExpr
typeOfUnquantifiedOp2 = unquantified ~> unquantified ~> unquantified

typeOfIf :: PolarityDSLExpr
typeOfIf =
  forAllPolarityTriples $ \pCond pArg1 pArg2 ->
    forAllPolarities $ \pRes ->
      ifPolarity pCond pArg1 pArg2 pRes
        .~~~> pCond
        ~> pArg1
        ~> pArg2
        ~> pRes

typeOfAt :: PolarityDSLExpr
typeOfAt = typeOfOp2 maxPolarity

-- | A quantifier over the tensors of a finite type is a finite conjunction or
-- disjunction of its predicate applied to constants.
typeOfQuantifyFiniteTensor :: PolarityDSLExpr
typeOfQuantifyFiniteTensor = forAllPolarities $ \pol -> (unquantified ~> unquantified) ~> (unquantified ~> pol) ~> pol

typeOfForeach :: PolarityDSLExpr
typeOfForeach = forAllPolarities $ \pol -> (unquantified ~> pol) ~> pol

typeOfNil :: PolarityDSLExpr
typeOfNil = unquantified

typeOfCons :: PolarityDSLExpr
typeOfCons = typeOfOp2 maxPolarity

typeOfFold :: PolarityDSLExpr
typeOfFold =
  forAllPolarityTriples $ \p1 p2 p3 ->
    maxPolarity p1 p2 p3 .~~~> (p1 ~> p2 ~> p3) ~> p2 ~> p1 ~> p3

typeOfMap :: PolarityDSLExpr
typeOfMap =
  forAllPolarities $ \p1 ->
    forAllPolarities $ \p2 ->
      (p1 ~> p2) ~> p1 ~> p2

typeOfQuantifier :: Quantifier -> PolarityDSLExpr
typeOfQuantifier q =
  forAll "f" type0 $ \tLam ->
    forAll "A" type0 $ \tRes ->
      quantifierPolarity q tLam tRes
        .~~~> tLam
        ~> tRes

typeOfIterate :: PolarityDSLExpr
typeOfIterate = ((type0 ~> type0) ~> type0 ~> type0) ~> unquantified ~> type0

typeOfVectorLiteral :: PolarityDSLExpr
typeOfVectorLiteral =
  forAll "n" unquantified $ \n ->
    iterate
      type0
      ( \fn maxSoFar ->
          forAll "p" tPol $ \p ->
            forAll "p_max" tPol $ \newMax ->
              maxPolarity maxSoFar p newMax .~~~> p ~> fn @@ [newMax]
      )
      n
      unquantified

typeOfStack :: PolarityDSLExpr
typeOfStack = typeOfVectorLiteral

--------------------------------------------------------------------------------
-- Type system
--------------------------------------------------------------------------------

instance HasTypeSystem PolarityBuiltin where
  convertFromStandardBuiltins = traverse $ traverseBuiltinsM convertToPolarityTypes . weakenMetas
  restrictDeclType = restrictDeclPolarityType
  restrictRecordAnnotatedAsTensor = restrictPolarityRecordAnnotatedAsTensor
  generaliseRecordDefinitions _ = False
  subtyping = Nothing
  additionalChecksAfterTyping = return
  auxiliaryDeclarations _ _ = []
  auxiliaryConstraints = Just polarityAuxiliaryConstraints

polarityAuxiliaryConstraints :: AuxiliaryConstraints PolarityBuiltin
polarityAuxiliaryConstraints =
  AuxiliaryConstraints
    { isAuxiliaryConstraint = const True,
      solveAuxiliaryInstanceConstraint = solvePolarityConstraint,
      generateDefaultAuxiliaryConstraint = return False,
      addAuxiliaryInputOutputConstraints = addFunctionAuxiliaryInputOutputConstraints (PolarityRelation . FunctionPolarity)
    }

pattern PolarityExpr :: Provenance -> Polarity -> GenericExpr hole meta PolarityBuiltin
pattern PolarityExpr p pol = Builtin p (Polarity pol)

freshPolarityMeta :: (MonadTypeChecker PolarityBuiltin m) => Provenance -> m (CheckingExpr PolarityBuiltin)
freshPolarityMeta p = freshMetaExpr p (TypeUniverse p 0) Relevant mempty

convertToPolarityTypes ::
  forall m.
  (MonadTypeChecker PolarityBuiltin m) =>
  BuiltinUpdate m Name MetaID Builtin PolarityBuiltin
convertToPolarityTypes p b args = case b of
  BuiltinFunction f -> do
    let args' = case f of
          StackTensor -> implicit (Builtin p (PolarityConstructor (NatLiteral (length args)))) : args
          _ -> args
    return $ normAppList (Builtin p (PolarityFunction f)) args'
  BuiltinConstructor c -> return $ normAppList (Builtin p (PolarityConstructor c)) args
  BuiltinType s -> case s of
    UnitType -> return $ PolarityExpr p Unquantified
    RatType {} -> weakenHoles <$> freshPolarityMeta p
    BoolType {} -> weakenHoles <$> freshPolarityMeta p
    IndexType -> return $ PolarityExpr p Unquantified
    EnumType {} -> return $ PolarityExpr p Unquantified
    TensorRecordType r -> return $ FreeVar p r
    NatType -> return $ PolarityExpr p Unquantified
    ListType -> return $ extractElementType b args
    VectorType -> return $ extractElementType b args
    TensorType -> return $ extractElementType b args
  DerivedFunction {} -> developerError $ "Derived builtin" <+> quotePretty b <+> "should have been unfolded"
  TypeClass {} -> monomorphisationError b args
  BuiltinCast {} -> monomorphisationError b args
  TypeClassOp {} -> monomorphisationError b args
  NatInDomainConstraint -> monomorphisationError b args

restrictDeclPolarityType ::
  forall m.
  (MonadTypeChecker PolarityBuiltin m) =>
  RestrictedDecl ->
  DeclProvenance ->
  CheckingType PolarityBuiltin ->
  m (CheckingType PolarityBuiltin)
restrictDeclPolarityType rDecl declProv declType = do
  freeEnv <- getFreeCtx (Proxy @PolarityBuiltin)
  let origin = freshInstanceOrigin $ InstanceTypeRestrictionOrigin $ TypeRestrictionOrigin freeEnv declProv (Left rDecl) declType

  case rDecl of
    RestrictedNetwork -> restrictPolarityNetworkType origin declProv declType
    RestrictedDataset -> assertUnquantifiedPolarity origin declProv declType
    RestrictedParameter {} -> assertUnquantifiedPolarity origin declProv declType
    RestrictedProperty -> return declType

restrictPolarityNetworkType ::
  forall m.
  (MonadTypeChecker PolarityBuiltin m) =>
  InstanceConstraintOrigin PolarityBuiltin ->
  DeclProvenance ->
  CheckingType PolarityBuiltin ->
  m (CheckingType PolarityBuiltin)
restrictPolarityNetworkType origin (_, p) networkType = do
  let inputPol = PolarityExpr p Unquantified
  let outputPol = PolarityExpr p Unquantified

  let inputPolBinder = Binder (BinderDisplayForm OnlyType False) Explicit Relevant inputPol
  let functionNetworkType = Pi p inputPolBinder outputPol
  createFreshUnificationConstraint p mempty (CheckingInstanceType origin) networkType functionNetworkType
  return networkType

assertUnquantifiedPolarity ::
  (MonadTypeChecker PolarityBuiltin m) =>
  InstanceConstraintOrigin PolarityBuiltin ->
  DeclProvenance ->
  CheckingType PolarityBuiltin ->
  m (CheckingType PolarityBuiltin)
assertUnquantifiedPolarity origin (_, p) t = do
  createFreshUnificationConstraint p mempty (CheckingInstanceType origin) (PolarityExpr p Unquantified) t
  return t

restrictPolarityRecordAnnotatedAsTensor ::
  forall m.
  (MonadTypeChecker PolarityBuiltin m) =>
  DeclProvenance ->
  [GenericRecordField (CheckingType PolarityBuiltin)] ->
  m ()
restrictPolarityRecordAnnotatedAsTensor (_ident, _p) _fields =
  return ()
