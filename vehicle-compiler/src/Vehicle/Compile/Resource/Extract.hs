-- | Functions for extracting the structured types of resources (see
-- `Vehicle.Compile.Resource`) from the types of their declarations.
module Vehicle.Compile.Resource.Extract
  ( getParameterType,
    getDatasetLayout,
    getNetworkType,
    getTensorRepresentation,
    resourceTypingError,
    summariseSize,
    summariseDims,
  )
where

import Control.Monad (filterM, forM, (<=<))
import Data.Bifunctor (first)
import Data.Foldable (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty (head)
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.Text (Text, pack)
import Data.Void (Void)
import Vehicle.Compile.Normalise.Force (deepEval, forceThunk)
import Vehicle.Compile.Normalise.Simplify (simplifyDims)
import Vehicle.Compile.Normalise.TypedValue (TypeValue (..), toTypeValue, pattern VTensorRecordType)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendlyEmptyCtx, prettyVerbose)
import Vehicle.Compile.Resource
import Vehicle.Data.Builtin.Standard (Builtin)
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface.Patterns
import Vehicle.Data.Variable.Bound.Context.Name (MonadNameContext (..), runFreshNameBoundContextT)
import Vehicle.Data.Variable.Free.Context
  ( MonadFreeContext (..),
    getInstantiatedRecordFields,
    getRecordFields,
    getTensorisableRecordFields,
  )

type MonadExtract m =
  ( MonadLogger m,
    MonadFreeContext Builtin m
  )

resourceTypingError :: Doc Void -> ForcedType Builtin -> m b
resourceTypingError doc invalidType =
  developerError $
    "Invalid"
      <+> doc
      <+> "type"
      <+> squotes (prettyVerbose invalidType)
      <+> "should have been caught during type-checking"

--------------------------------------------------------------------------------
-- Parameters

getParameterType ::
  (MonadExtract m) =>
  UnforcedType Builtin ->
  m (ParameterType (Thunk Builtin))
getParameterType typ = do
  forcedType <- runFreshNameBoundContextT $ forceThunk typ
  case toTypeValue forcedType of
    VTensorType tType _ -> do
      forcedElementType <- runFreshNameBoundContextT $ forceThunk tType
      case forcedElementType of
        IBoolType -> return ParameterBoolType
        IRatType -> return ParameterRealType
        IIndexType size -> return $ ParameterIndexType size
        _ -> resourceTypingError "parameter" forcedType
    VNatType {} -> return ParameterNatType
    _ -> resourceTypingError "parameter" forcedType

--------------------------------------------------------------------------------
-- Datasets

-- | Finds the types of the files that the values of a dataset are divided
-- between. A tensor record is a tensor, and so is stored in a single file,
-- whereas each field of any other record has a file of its own.
getDatasetLayout ::
  (MonadExtract m) =>
  UnforcedType Builtin ->
  m (DatasetLayout (Thunk Builtin) (DatasetType (Thunk Builtin) (Thunk Builtin)))
getDatasetLayout typ = do
  forcedType <- runFreshNameBoundContextT $ forceThunk typ
  case toTypeValue forcedType of
    VListType tElem -> DatasetListType <$> getDatasetLayout tElem
    VVectorType tElem dim -> (`DatasetVectorType` dim) <$> getDatasetLayout tElem
    VTensorType tElem dims -> DatasetSingleFile <$> getDatasetTensorType tElem dims
    VTypeFreeVar ident [] -> do
      fieldDeclarations <- getRecordFields (Proxy @Builtin) ident
      fields <- forM fieldDeclarations $ \(field, fieldType) ->
        (nameOf field,) <$> getDatasetLayout (Unforced emptyBoundEnv fieldType)
      case fields of
        f : fs -> return $ DatasetFilePerField ident (f :| fs)
        [] -> resourceTypingError "dataset" forcedType
    VTypeFreeVar _ (_ : _) -> resourceTypingError "dataset" forcedType
    _ -> DatasetSingleFile . DatasetElementType <$> getDatasetElementType (Forced forcedType)

getDatasetTensorType ::
  (MonadExtract m) =>
  UnforcedType Builtin ->
  UnforcedDims Builtin ->
  m (DatasetType (Thunk Builtin) (Thunk Builtin))
getDatasetTensorType tElem dims = do
  forcedTElem <- runFreshNameBoundContextT $ forceThunk tElem
  forcedDims <- runFreshNameBoundContextT $ forceThunk dims
  case (forcedTElem, forcedDims) of
    -- The name of a tensor record is scoped as a tensor of rank zero.
    (VTensorRecordType ident, IDimNil) -> do
      fields <- getRecordFields (Proxy @Builtin) ident
      DatasetRecordType ident <$> traverse (\(field, fieldType) -> (nameOf field,) <$> getFieldType fieldType) fields
    _ -> DatasetTensorType <$> getDatasetElementType tElem <*> pure dims
  where
    -- The fields of a tensor record are always tensors.
    getFieldType fieldType = do
      forcedType <- runFreshNameBoundContextT $ forceThunk (Unforced emptyBoundEnv fieldType)
      case toTypeValue forcedType of
        VTensorType tFieldElem fieldDims -> getDatasetTensorType tFieldElem fieldDims
        _ -> resourceTypingError "tensor record field" forcedType

getDatasetElementType ::
  (MonadExtract m) =>
  UnforcedType Builtin ->
  m (DatasetElementType (Thunk Builtin))
getDatasetElementType tElem = do
  forcedTElem <- runFreshNameBoundContextT $ forceThunk tElem
  case forcedTElem of
    IRatType -> return DatasetRealType
    INatType -> return DatasetNatType
    IIndexType size -> return $ DatasetIndexType size
    _ -> resourceTypingError "dataset element" forcedTElem

--------------------------------------------------------------------------------
-- Networks

-- | The structured type of a network, i.e. of the tensors that it operates on
-- rather than those that the specification sees if it has codings. The provided function is used to calculate
-- the shapes of the input and output tensors.
getNetworkType ::
  forall m dims.
  (MonadExtract m, MonadNameContext m) =>
  (InputOrOutput -> UnforcedDims Builtin -> m dims) ->
  DefNetworkInfo (Type Builtin) ->
  m (NetworkType dims)
getNetworkType tensorDimensions info =
  NetworkType
    <$> ioType Input (defNetworkInputs info)
    <*> ioType Output (defNetworkOutputs info)
  where
    -- The type-checker guarantees that the types that the network operates on
    -- are either a tensor, a tensor of tensor records (including a single
    -- record), or the record generated for several inputs (or outputs), whose
    -- fields are such tensors. In the last case, the network is multi-modal,
    -- with an input (or output) for each field of the record in the order in
    -- which the fields are declared. The name of a tensor record is scoped as
    -- a tensor, and so the type is only a free variable for a generated record.
    ioType :: InputOrOutput -> NetworkPorts (Type Builtin) -> m (NetworkIOType dims)
    ioType io NetworkPorts {..} = do
      forcedType <- forceThunk (Unforced emptyBoundEnv portsType)
      case toTypeValue forcedType of
        VTypeFreeVar ident typeArgs -> do
          fields <- getInstantiatedRecordFields ident typeArgs
          MultiModal ident <$> traverse (\(name, typ) -> (name,) <$> tensorRepresentation io (codedTypeOr typ (find ((== name) . portName) declaredPorts))) fields
        _ -> UniModal <$> tensorRepresentation io (codedTypeOr (Unforced emptyBoundEnv portsType) (Just (NonEmpty.head declaredPorts)))

    -- The network operates on the type of the port, unless it has a coding.
    codedTypeOr :: UnforcedType Builtin -> Maybe (NetworkPort (Type Builtin)) -> UnforcedType Builtin
    codedTypeOr typ port = maybe typ (Unforced emptyBoundEnv . codedType) (portCoding =<< port)

    -- The representation of a tensor or of a tensor of tensor records.
    tensorRepresentation :: InputOrOutput -> UnforcedType Builtin -> m (TensorRepresentation NetworkBaseType dims)
    tensorRepresentation io typ = do
      -- The dimensions of a type with a coding are the result of an append.
      maybeRep <- getTensorRepresentation (tensorDimensions io . Forced <=< simplifyDims) typ
      case maybeRep of
        Just rep -> return $ first (const NetworkRatType) rep
        Nothing -> do
          forcedType <- forceThunk typ
          resourceTypingError ("network" <+> pretty io <+> "tensor") forcedType

--------------------------------------------------------------------------------
-- Tensor representations

-- | The representation of a tensor-like type, i.e. a tensor or a tensor of
-- tensor records (including a single record), or `Nothing` if the type is
-- not tensor-like. The provided function is used to calculate the dimensions
-- of the tensors.
getTensorRepresentation ::
  forall m dims.
  (MonadExtract m, MonadNameContext m) =>
  (UnforcedDims Builtin -> m dims) ->
  UnforcedType Builtin ->
  m (Maybe (TensorRepresentation () dims))
getTensorRepresentation tensorDimensions = go
  where
    go :: UnforcedType Builtin -> m (Maybe (TensorRepresentation () dims))
    go typ = do
      forcedType <- forceThunk typ
      case toTypeValue forcedType of
        VTensorType tensorElem dims -> do
          forcedTensorElem <- forceThunk tensorElem
          case forcedTensorElem of
            VTensorRecordType ident -> do
              fields <- getTensorisableRecordFields ident
              maybeRecFields <- traverse (\(name, fieldType) -> fmap (name,) <$> go (Unforced emptyBoundEnv fieldType)) fields
              forcedDims <- forceThunk dims
              case (sequence maybeRecFields, forcedDims) of
                (Nothing, _) -> return Nothing
                (Just recFields, IDimNil) -> return $ Just $ RecordTensor ident recFields
                (Just recFields, _) -> Just <$> (TensorOfRecords <$> tensorDimensions dims <*> pure (RecordTensor ident recFields))
            _ -> Just . PlainTensor () <$> tensorDimensions dims
        _ -> return Nothing

--------------------------------------------------------------------------------
-- Summaries

-- | Summarises the size of a dimension, which may depend on the value of
-- parameters that are not known.
summariseSize ::
  (MonadExtract m) =>
  Thunk Builtin ->
  m SizeSummary
summariseSize size = do
  forcedSize <- runFreshNameBoundContextT $ forceThunk size
  case forcedSize of
    INatLiteral n -> return $ KnownSize n
    _ -> uncurry OpaqueSize <$> summariseOpaque forcedSize

-- | The printed form of a value that cannot be reduced any further, along with
-- the names of the parameters that it depends on.
summariseOpaque ::
  (MonadExtract m) =>
  ForcedValue Builtin ->
  m (Text, [Name])
summariseOpaque value = do
  -- Fully evaluate the value so that any definitions that depend on
  -- parameters are unfolded, and then find the parameters remaining.
  expr <- runFreshNameBoundContextT $ deepEval (Forced value)
  let text = pack $ show $ prettyFriendlyEmptyCtx expr
  parameters <- filterM isParameter (Set.toList $ freeVarsIn expr)
  return (text, fmap nameOf parameters)
  where
    isParameter ident = do
      decl <- getDeclEntry (Proxy @Builtin) ident
      return $ case decl of
        DefParameter {} -> True
        _ -> False

-- | Summarises the list of dimensions of a tensor, returning `Nothing` if
-- the list cannot be reduced to a fixed number of dimensions.
summariseTensorDims ::
  (MonadExtract m) =>
  Thunk Builtin ->
  m (Maybe [SizeSummary])
summariseTensorDims dims = do
  forcedDims <- runFreshNameBoundContextT $ forceThunk dims
  case forcedDims of
    IDimNil -> return $ Just []
    IDimCons d ds -> do
      size <- summariseSize d
      fmap (size :) <$> summariseTensorDims ds
    _ -> return Nothing

-- | Summarises the dimensions of a tensor, which may depend on the value of
-- parameters that are not known.
summariseDims ::
  (MonadExtract m) =>
  Thunk Builtin ->
  m DimsSummary
summariseDims dims = do
  maybeSizes <- summariseTensorDims dims
  case maybeSizes of
    Just sizes -> return $ KnownDims sizes
    Nothing -> do
      forcedDims <- runFreshNameBoundContextT $ forceThunk dims
      uncurry OpaqueDims <$> summariseOpaque forcedDims
