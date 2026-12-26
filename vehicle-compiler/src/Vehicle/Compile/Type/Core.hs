{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Compile.Type.Core where

import Data.List.NonEmpty (NonEmpty)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Proxy (Proxy)
import Data.Serialize (Serialize)
import Data.Void (Void)
import GHC.Generics (Generic)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Meta.Set (MetaSet)
import Vehicle.Compile.Type.Meta.Set qualified as MetaSet
import Vehicle.Data.AST.Provenance.Traversable
import Vehicle.Data.Code.ForcedValue (ForcedValueWithMetas, GenericForcedValue (..), ThunkWithMetas, UnforcedSpineWithMetas, UnforcedTypeWithMetas)
import Vehicle.Data.Variable.Bound.Context.Generic.Core
import Vehicle.Data.Variable.Bound.Context.Name.Core (NamedBoundCtx)

--------------------------------------------------------------------------------
-- Constraints
--------------------------------------------------------------------------------

--------------------------------------------------------------------------------
-- Blocking status

-- | Denotes whether a constraint is blocked and if so what metas it is blocked
-- on.
newtype BlockingStatus = BlockingStatus (Maybe MetaSet)
  deriving stock (Show)

instance Pretty BlockingStatus where
  pretty (BlockingStatus status) = case status of
    Nothing -> ""
    Just v -> prettyFlatList (fmap pretty (MetaSet.toList v))

unknownBlockingStatus :: BlockingStatus
unknownBlockingStatus = BlockingStatus Nothing

isStillBlocked :: (MetaID -> Bool) -> BlockingStatus -> Bool
isStillBlocked isSolved (BlockingStatus status) =
  -- If unknown then not blocked, otherwise blocked if none of the blocking
  -- metas are solved.
  maybe False (not . any isSolved . MetaSet.toList) status

--------------------------------------------------------------------------------
-- Constraint contexts

newtype ConstraintID = ConstraintID
  { unConstraintID :: Int
  }
  deriving stock (Show, Ord, Eq)
  deriving newtype (Num)

instance Pretty ConstraintID where
  pretty (ConstraintID cid) = "#" <> pretty cid

data ConstraintContext builtin = ConstraintContext
  { -- | The id for the constraint, used primarily for logging purposes.
    constraintID :: ConstraintID,
    -- | Which term in the source code directly caused the constraint to be instantiated
    creationProvenance :: Provenance,
    -- | The set of metas blocking progress on this constraint.
    -- If |Nothing| then the set is unknown.
    blockedBy :: BlockingStatus,
    -- | The set of bound variables in scope at the point the constraint was generated.
    boundContext :: BoundCtx (CheckingType builtin)
  }
  deriving stock (Show)

instance Pretty (ConstraintContext builtin) where
  pretty ctx = pretty (blockedBy ctx)

-- <+> "<boundCtx=" <> pretty (length (boundContext ctx)) <> ">"

instance HasProvenance (ConstraintContext builtin) where
  provenanceOf (ConstraintContext _ creationProvenance _ _) = creationProvenance

instance HasBoundCtx (ConstraintContext builtin) (CheckingType builtin) where
  boundContextOf = boundContext

blockCtxOn :: MetaSet -> ConstraintContext builtin -> ConstraintContext builtin
blockCtxOn metas (ConstraintContext cid creationProv _ ctx) =
  let status = BlockingStatus (Just metas)
   in ConstraintContext cid creationProv status ctx

updateConstraintBoundCtx ::
  ConstraintContext builtin ->
  (BoundCtx (CheckingType builtin) -> BoundCtx (CheckingType builtin)) ->
  ConstraintContext builtin
updateConstraintBoundCtx ConstraintContext {..} updateFn =
  ConstraintContext {boundContext = updateFn boundContext, ..}

setConstraintBoundCtx ::
  ConstraintContext builtin ->
  BoundCtx (CheckingType builtin) ->
  ConstraintContext builtin
setConstraintBoundCtx ctx v = updateConstraintBoundCtx ctx (const v)

contextDBLevel :: ConstraintContext builtin -> Lv
contextDBLevel = boundCtxLv . boundContext

--------------------------------------------------------------------------------
-- Application constraints

-- | A constraint that says when the unchecked arguments to the function are correctly
-- augmented with the suitable missing implicits and instance arguments, then it has
-- the current expected type.
data ArgInsertionProblem builtin = ArgInsertionProblem
  { originalFun :: CheckingExpr builtin,
    originalArgs :: [UncheckedArg builtin],
    originalType :: CheckingType builtin,
    checkedArgs :: [CheckingArg builtin],
    currentExpectedType :: CheckingType builtin,
    uncheckedArgs :: [UncheckedArg builtin],
    contextRelevance :: Relevance
  }
  deriving stock (Show)

data ApplicationConstraint builtin = InferArgs
  { typeSolution :: MetaID,
    exprSolution :: MetaID,
    argInsertionProblem :: ArgInsertionProblem builtin
  }
  deriving stock (Show)

solutionSoFar :: ArgInsertionProblem builtin -> CheckingExpr builtin
solutionSoFar ArgInsertionProblem {..} = normAppList originalFun (reverse checkedArgs)

type instance
  WithContext (ApplicationConstraint builtin) =
    Contextualised (ApplicationConstraint builtin) (ConstraintContext builtin)

--------------------------------------------------------------------------------
-- Instance constraints

data InstanceArgOrigin builtin = ArgOrigin
  { checkedInstanceOp :: CheckingExpr builtin,
    checkedInstanceOpArgs :: [UncheckedArg builtin],
    checkedInstanceOpType :: CheckingType builtin,
    checkedInstanceType :: CheckingType builtin
  }
  deriving stock (Show)

-- | Records that an instance constraint was derived from a constraint on a
-- field of a record. The instances generated for records (e.g. comparisons
-- and quantifiers) require an instance for each of the record's fields, and
-- name the instance argument after the field. For example solving
-- `HasQuantifier Point` via the instance:
--
--    recordPointHasQuantifier : {{HasQuantifier Real}} -> {{HasQuantifier Real}} -> HasQuantifier Point
--
-- derives a constraint `HasQuantifier Real` for each of the fields `x` and
-- `y` of `Point`. This allows errors to refer to the field that caused the
-- failure.
data RecordFieldDerivation = RecordFieldDerivation
  { derivedFromRecord :: Identifier,
    derivedFromField :: Name
  }
  deriving stock (Show)

data InstanceTypeRestrictionOrigin builtin = TypeRestrictionOrigin
  { freeEnv :: FreeCtx builtin,
    restrictedDeclProv :: DeclProvenance,
    restrictedDeclSort :: Either RestrictedDecl RestrictedRecordField,
    restrictedDeclType :: CheckingType builtin
  }
  deriving stock (Show)

-- | What caused the original instance constraint to be created.
data InstanceConstraintSource builtin
  = InstanceArgOrigin (InstanceArgOrigin builtin)
  | InstanceTypeRestrictionOrigin (InstanceTypeRestrictionOrigin builtin)
  deriving stock (Show)

data InstanceConstraintOrigin builtin = InstanceConstraintOrigin
  { instanceSource :: InstanceConstraintSource builtin,
    -- | If the constraint was derived from the constraints of the instances
    -- used to solve the original constraint, then the record fields that led
    -- to it, outermost first. See `RecordFieldDerivation`.
    instanceDerivation :: [RecordFieldDerivation]
  }
  deriving stock (Show)

-- | The origin of an instance constraint that has not been derived from
-- another one.
freshInstanceOrigin :: InstanceConstraintSource builtin -> InstanceConstraintOrigin builtin
freshInstanceOrigin source = InstanceConstraintOrigin source []

type InstanceHead builtin = Either Identifier builtin

data InstanceGoal builtin = InstanceGoal
  { goalTelescope :: CheckingTelescope builtin,
    goalHead :: InstanceHead builtin,
    goalSpine :: UnforcedSpineWithMetas builtin
  }
  deriving stock (Show)

goalExpr :: InstanceGoal builtin -> ForcedValueWithMetas builtin
goalExpr InstanceGoal {..} =
  case goalHead of
    Left ident -> VFreeVar ident goalSpine
    Right builtin -> VBuiltin builtin goalSpine

-- | A candidate for solving an instance constraint. Candidates stored in the
-- instance database contain no meta-variables, but those from the bound context
-- during type-checking may contain meta-variables.
data InstanceCandidate meta builtin = InstanceCandidate
  { candidateExpr :: GenericExpr Void meta builtin,
    candidateSolution :: GenericExpr Void meta builtin,
    candidatePriority :: Maybe InstancePriority
  }
  deriving stock (Generic, Show)
  deriving anyclass (Serialize, ProvenanceTraversable)

weakenInstanceCandidate :: InstanceCandidate Void builtin -> InstanceCandidate MetaID builtin
weakenInstanceCandidate InstanceCandidate {..} =
  InstanceCandidate
    { candidateExpr = weakenMetas candidateExpr,
      candidateSolution = weakenMetas candidateSolution,
      ..
    }

findInstanceGoalHead :: GenericExpr hole meta builtin -> Either (GenericExpr hole meta builtin) (InstanceHead builtin)
findInstanceGoalHead = \case
  Pi _ binder body
    | not (isExplicit binder) -> findInstanceGoalHead body
  App (Builtin _ b) _ -> Right $ Right b
  Builtin _ b -> Right $ Right b
  App (FreeVar _ v) _ -> Right $ Left v
  FreeVar _ v -> Right $ Left v
  expr -> Left expr

type instance
  WithContext (InstanceCandidate MetaID builtin) =
    Contextualised (InstanceCandidate MetaID builtin) (BoundCtx (CheckingType builtin))

-- | A candidate that was rejected, along with the error that caused it to be rejected.
type FailedInstanceCandidate builtin = (WithContext (InstanceCandidate MetaID builtin), TypingError builtin)

type PossibleInstanceCandidate builtin = WithContext (InstanceCandidate MetaID builtin)

type InstanceCandidateState builtin =
  ( [PossibleInstanceCandidate builtin],
    [FailedInstanceCandidate builtin]
  )

data InstanceConstraint builtin = Resolve
  { instanceOrigin :: InstanceConstraintOrigin builtin,
    instanceSolution :: MetaID,
    instanceRelevance :: Relevance,
    instanceCandidateState :: Maybe (InstanceCandidateState builtin),
    instanceGoal :: InstanceGoal builtin
  }
  deriving stock (Show)

type instance
  WithContext (InstanceConstraint builtin) =
    Contextualised (InstanceConstraint builtin) (ConstraintContext builtin)

type InstanceConstraintInfo builtin =
  ( ConstraintContext builtin,
    InstanceConstraintOrigin builtin
  )

-- | Stores the list of instance candidates currently in scope.
-- We use a HashMap rather than an ordinary Map as not all builtins may be
-- totally ordered (e.g. PolarityBuiltin and LinearityBuiltin)
newtype InstanceDatabase builtin = InstanceDatabase
  { instances :: Map (InstanceHead builtin) [InstanceCandidate Void builtin]
  }
  deriving stock (Generic)
  deriving anyclass (Serialize, ProvenanceTraversable)

emptyInstanceDatabase :: (Ord builtin) => InstanceDatabase builtin
emptyInstanceDatabase = InstanceDatabase mempty

lookupInstances :: (Ord builtin) => InstanceGoal builtin -> InstanceDatabase builtin -> [InstanceCandidate MetaID builtin]
lookupInstances goal database = weakenInstanceCandidate <$> Map.findWithDefault [] (goalHead goal) (instances database)

insertInstanceIntoDatabase ::
  (Ord builtin) =>
  InstanceHead builtin ->
  InstanceCandidate Void builtin ->
  InstanceDatabase builtin ->
  InstanceDatabase builtin
insertInstanceIntoDatabase instanceHead instanceCandidate InstanceDatabase {..} =
  InstanceDatabase
    { instances = Map.insertWith (<>) instanceHead [instanceCandidate] instances
    }

--------------------------------------------------------------------------------
-- Unification constraints

data CheckingExprType builtin = CheckingExpr
  { -- | The bound context that the expression and both types live in.
    -- This may be smaller than the context of the unification constraint,
    -- as the solver extends the context when it goes under binders.
    checkedExprCtx :: BoundCtx (CheckingType builtin),
    checkedExpr :: Either (Maybe Name) (UncheckedExpr builtin),
    checkedExprExpectedType :: CheckingType builtin,
    checkedExprActualType :: CheckingExpr builtin
  }
  deriving stock (Show)

data UnificationConstraintOrigin builtin
  = CheckingExprType (CheckingExprType builtin)
  | CheckingInstanceType (InstanceConstraintOrigin builtin)
  deriving stock (Show)

-- | A constraint representing that a pair of expressions should be equal
data UnificationConstraint builtin
  = Unify
      (UnificationConstraintOrigin builtin)
      (ThunkWithMetas builtin)
      (ThunkWithMetas builtin)
  deriving stock (Show)

type instance
  WithContext (UnificationConstraint builtin) =
    Contextualised (UnificationConstraint builtin) (ConstraintContext builtin)

--------------------------------------------------------------------------------
-- Coercion constraints

-- | A constraint that says that the checked expression, which has the actual
-- type, can be used where a value of the expected type is required, possibly
-- after a coercion has been inserted around it. The expression and both types
-- live in the bound context of the constraint. The meta-variable stands for
-- the resulting (possibly coerced) expression.
--
-- These are only generated by type systems that use coercive subtyping (see
-- `usesCoercions`).
data CoercionConstraint builtin = Coerce
  { -- | The expression as originally written, used for error messages.
    coercionOriginalExpr :: UncheckedExpr builtin,
    -- | The checked expression that may need to be coerced.
    coercedExpr :: CheckingExpr builtin,
    coercionActualType :: CheckingType builtin,
    coercionExpectedType :: CheckingType builtin,
    coercionSolution :: MetaID
  }
  deriving stock (Show)

type instance
  WithContext (CoercionConstraint builtin) =
    Contextualised (CoercionConstraint builtin) (ConstraintContext builtin)

--------------------------------------------------------------------------------
-- Constraint

data Constraint builtin
  = -- | Represents that the two contained expressions should be equal.
    UnificationConstraint (UnificationConstraint builtin)
  | -- | Represents that the provided type must have the required functionality
    InstanceConstraint (InstanceConstraint builtin)
  | -- | Represents an implicit/instance application argument insertion problem
    ApplicationConstraint (ApplicationConstraint builtin)
  | -- | Represents that an expression should be coerced to the expected type.
    CoercionConstraint (CoercionConstraint builtin)
  deriving stock (Show)

type instance
  WithContext (Constraint builtin) =
    Contextualised (Constraint builtin) (ConstraintContext builtin)

blockConstraintOn ::
  Contextualised c (ConstraintContext builtin) ->
  MetaSet ->
  Contextualised c (ConstraintContext builtin)
blockConstraintOn (WithContext c ctx) metas = WithContext c (blockCtxOn metas ctx)

isBlocked :: (MetaID -> Bool) -> ConstraintContext builtin -> Bool
isBlocked isSolved ctx = isStillBlocked isSolved (blockedBy ctx)

constraintIsBlocked :: (MetaID -> Bool) -> Contextualised c (ConstraintContext builtin) -> Bool
constraintIsBlocked isSolved c = isBlocked isSolved (contextOf c)

--------------------------------------------------------------------------------
-- Typing errors
--------------------------------------------------------------------------------

data MissingExplicitArgError builtin = MissingExplicitArgError
  { _ctx :: NamedBoundCtx,
    explicitBinder :: CheckingBinder builtin,
    nonExplicitArg :: UncheckedArg builtin
  }
  deriving stock (Show)

data RelevantUseOfIrrelevantVariableError builtin = RelevantUseOfIrrelevantVariableError
  { _proxy :: Proxy builtin,
    _provenance :: Provenance,
    irrelevantVariableName :: Name
  }
  deriving stock (Show)

data FunctionTypeMismatchError builtin = FunctionTypeMismatchError
  { _ctx :: NamedBoundCtx,
    originalFunction :: CheckingExpr builtin,
    nonFunctionType :: CheckingExpr builtin,
    currentUncheckedArgs :: [UncheckedArg builtin]
  }
  deriving stock (Show)

data FailedUnificationConstraintsError builtin = FailedUnificationConstraintsError
  { _freeCtx :: FreeCtx builtin,
    failedConstraints :: NonEmpty (WithContext (UnificationConstraint builtin))
  }
  deriving stock (Show)

data FailedInstanceConstraintError builtin = FailedInstanceConstraintError
  { _freeCtx :: FreeCtx builtin,
    failedConstraint :: WithContext (InstanceConstraint builtin),
    exploredCandidates :: [FailedInstanceCandidate builtin]
  }
  deriving stock (Show)

-- | Errors thrown during type-checking
data TypingError builtin
  = MissingExplicitArg (MissingExplicitArgError builtin)
  | FunctionTypeMismatch (FunctionTypeMismatchError builtin)
  | RelevantUseOfIrrelevantVariable (RelevantUseOfIrrelevantVariableError builtin)
  | FailedUnificationConstraints (FailedUnificationConstraintsError builtin)
  | FailedInstanceConstraint (FailedInstanceConstraintError builtin)
  | FailedIndexConstraintTooBig (ConstraintContext builtin) Int Int
  | FailedIndexConstraintUnknown (ConstraintContext builtin) (ThunkWithMetas builtin) (UnforcedTypeWithMetas builtin)
  | UnsolvedConstraints (NonEmpty (WithContext (Constraint builtin)))
  | UnsolvedMetas (Proxy builtin) (NonEmpty (MetaID, Provenance))
  | InvalidInstanceHead DeclProvenance (CheckingExpr builtin)
  | NonTypeClassInstanceHead (Proxy builtin) DeclProvenance Identifier
  | QuantifiedIfCondition (ConstraintContext builtin)
  | InvalidCaseExpression Provenance CaseExpressionError
  | InvalidNetworkCoding Provenance (CodedPort builtin) NetworkCodingError
  deriving stock (Show)

-- | An input or output of a network that has a coding.
data CodedPort builtin = CodedPort
  { codedPortNetwork :: Identifier,
    codedPortIO :: InputOrOutput,
    codedPortName :: Name,
    codedPortType :: CheckingType builtin
  }
  deriving stock (Show)

-- | The reasons why it may be impossible to work out which dimensions of the
-- type of an input or output of a network its coding applies to.
data NetworkCodingError
  = -- | The type of the port is not a tensor.
    CodedPortNotTensor
  | -- | The type of the coding does not fix its number of dimensions.
    CodingOfUnknownDimensions
  | -- | The number of dimensions of the type of the port is not known.
    PortOfUnknownDimensions
  | -- | The coding has more dimensions (given first) than the port.
    CodingOfTooManyDimensions Int Int
  deriving stock (Show)

-- | The reasons why the alternatives of a case expression may be invalid. The
-- expressions involved are printed when the error is detected, as only then
-- are the names of the variables in scope known.
data CaseExpressionError
  = -- | The size of the type of the scrutinee (given) is not a constant.
    CaseOnTypeOfUnknownSize (Doc Void)
  | -- | The pattern (given) is not a constructor of the type (given).
    CasePatternNotConstructor (Doc Void) (Doc Void)
  | -- | The pattern (given) matches the same constructor as an earlier one.
    CaseRedundantPattern (Doc Void)
  | -- | A wildcard is followed by further alternatives.
    CaseWildcardNotLast
  | -- | A wildcard follows alternatives that match every constructor.
    CaseUnreachableWildcard
  | -- | The alternatives do not match the constructors (given).
    CaseNonExhaustive (NonEmpty (Doc Void))
  deriving stock (Show)

--------------------------------------------------------------------------------
-- Restrictions on decl types
--------------------------------------------------------------------------------
-- The set of declarations that have type restrictions

data RestrictedDecl
  = RestrictedParameter ParameterSort
  | RestrictedProperty
  | -- | The type of a single input or output of a network.
    RestrictedNetwork RestrictedNetworkPort
  | RestrictedDataset
  deriving stock (Show)

-- | An input or output of a network, as declared by the user.
data RestrictedNetworkPort = RestrictedNetworkPort
  { declaredPortIO :: InputOrOutput,
    -- | The name of the port, if the network declares several inputs (or
    -- outputs). Otherwise it is identified by being the only one.
    declaredPortName :: Maybe Name
  }
  deriving stock (Show)

instance Pretty RestrictedNetworkPort where
  pretty RestrictedNetworkPort {..} = pretty declaredPortIO <> maybe "" (\name -> " " <> quotePretty name) declaredPortName

data RestrictedRecordField
  = FieldTypeIsAllowed FieldName
  | FieldTypesMatch FieldName FieldName
  deriving stock (Show)

instance Pretty RestrictedRecordField where
  pretty = \case
    _ -> "tensor record"

instance Pretty RestrictedDecl where
  pretty = \case
    RestrictedParameter {} -> "parameter"
    RestrictedProperty {} -> "property"
    RestrictedNetwork port -> "the" <+> pretty port <+> "of network"
    RestrictedDataset {} -> "dataset"
