module Vehicle.Compile.ExpandResources.Network
  ( checkNetwork,
    getTensorRecordShape,
  )
where

import Control.Monad (unless)
import Control.Monad.Except (MonadError (..))
import Data.Map qualified as Map
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Core
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.TypedValue
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.Tensor (TensorShape)
import Vehicle.Data.Variable.Bound.Context.Name (MonadNameContext (addNameToContext), runFreshNameBoundContextT)
import Vehicle.Data.Variable.Free.Context (getInstantiatedRecordFields, getTensorisableRecordFields, isTensorRecord)
import Vehicle.Verify.Core (NetworkContextInfo (..))

--------------------------------------------------------------------------------
-- Network typing

checkNetwork ::
  forall m.
  (MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  FilePath ->
  m NetworkContextInfo
checkNetwork decl networkType filePath = do
  typ <- runFreshNameBoundContextT $ getNetworkType decl networkType
  return $ NetworkContextInfo filePath typ

-- | Decomposes the Pi types in a network type signature, checking that the
--  binders are explicit and their types are equal.
getNetworkType ::
  forall m.
  (MonadExpandResources m, MonadNameContext m) =>
  DeclProvenance ->
  Type Builtin ->
  m NetworkType
getNetworkType decl networkType = do
  forcedType <- forceThunk $ Unforced emptyBoundEnv networkType
  case forcedType of
    VPi binder closure
      | visibilityOf binder /= Explicit ->
          resourceTypingError "network" forcedType
      | otherwise -> do
          inputType <- ioType Input (typeOf binder)
          outputType <- addNameToContext binder $ ioType Output (extendClosureWithBound closure binder 0)
          return $ NetworkType inputType outputType
    _ -> developerError "Should have caught the fact that the network type is not a function during type-checking"
  where
    gluedType :: GluedType Builtin
    gluedType =
      -- This is a hack...
      Glued networkType (Unforced emptyBoundEnv networkType)

    -- The type-checker guarantees that the input and output types of the network
    -- are either a tensor, a `@tensor` record, or a record whose fields are
    -- tensors or `@tensor` records. In the last case, the network is
    -- multi-modal, with an input (or output) for each field of the record in
    -- the order in which the fields are declared.
    ioType :: InputOrOutput -> UnforcedType Builtin -> m NetworkIOType
    ioType io tElem = do
      forcedType <- forceThunk tElem
      case toTypeValue forcedType of
        VTypeFreeVar ident typeArgs -> do
          isTensor <- isTensorRecord ident
          if isTensor
            then UniModal <$> tensorRepresentation io tElem
            else do
              fields <- getInstantiatedRecordFields ident typeArgs
              MultiModal ident <$> traverse (\(name, typ) -> (name,) <$> tensorRepresentation io typ) fields
        _ -> UniModal <$> tensorRepresentation io tElem

    -- The representation of a tensor or a `@tensor` record.
    tensorRepresentation :: InputOrOutput -> UnforcedType Builtin -> m (TensorRepresentation NetworkBaseType)
    tensorRepresentation io tElem = do
      forcedType <- forceThunk tElem
      case toTypeValue forcedType of
        VTensorType _ dims -> do
          shape <- tensorDimensions io dims
          return $ PlainTensor NetworkRatType shape
        VTypeFreeVar ident _spine -> do
          isTensor <- isTensorRecord ident
          unless isTensor $
            resourceTypingError ("network" <+> pretty io <+> "tensor") forcedType
          fields <- getTensorisableRecordFields ident
          recFields <- traverse (\(name, typ) -> (name,) <$> tensorRepresentation io (Unforced emptyBoundEnv typ)) fields
          return $ RecordTensor ident recFields
        _ -> resourceTypingError ("network" <+> pretty io <+> "tensor") forcedType

    tensorDimensions :: InputOrOutput -> UnforcedDims Builtin -> m TensorShape
    tensorDimensions io dims = do
      forcedDims <- forceThunk dims
      case toDimensionsValue forcedDims of
        VDimsNil -> return []
        VDimsCons d ds -> (:) <$> tensorDimension io d <*> tensorDimensions io ds
        _ -> throwError [NetworkTypeHasVariableSizeTensor decl gluedType dims io]

    tensorDimension :: InputOrOutput -> UnforcedDims Builtin -> m Int
    tensorDimension io dim = do
      forcedDim <- forceThunk dim
      case forcedDim of
        INatLiteral n -> return n
        VFreeVar varIdent _ -> do
          implicitParameters <- getInferableParameterContext
          case Map.lookup varIdent implicitParameters of
            Just (_, _, Nothing) -> throwError [NetworkTypeHasImplicitSizeTensor decl gluedType varIdent io]
            Just (_, _, Just (_, _, d)) -> return d
            Nothing -> do
              explicitParameters <- getExplicitParameterContext
              case Map.lookup varIdent explicitParameters of
                Nothing -> throwError [NetworkTypeHasVariableSizeTensor decl gluedType dim io]
                Just value -> tensorDimension io value
        _ -> throwError [NetworkTypeHasVariableSizeTensor decl gluedType dim io]
