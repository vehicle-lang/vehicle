module Vehicle.Compile.Variable
  ( createUserVar,
    getQuantifiedVariableTypeName,
  )
where

-- Needed as Applicative is exported by Prelude in GHC 9.6 and above.
import Control.Monad (when)
import Control.Monad.Except (MonadError (..))
import Data.Text (Text)
import Vehicle.Compile.Error
import Vehicle.Compile.Normalise.Force (MonadNorm, forceThunk)
import Vehicle.Compile.Normalise.TypedValue
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyVerbose)
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Tensor.Representation (TensorRepresentation (..))
import Vehicle.Data.Variable.Bound.Context.Name
import Prelude hiding (Applicative (..))

--------------------------------------------------------------------------------
-- Extraction

type MonadCreateUserVar m =
  (MonadBackend m, MonadNorm Builtin m)

createUserVar ::
  (MonadCreateUserVar m) =>
  DeclProvenance ->
  NamedBoundCtx ->
  UnforcedBinder Builtin ->
  m (UnforcedDims Builtin)
createUserVar propertyProvenance namedCtx binder = do
  let varName = getBinderName binder
  checkUserVariableNameIsUnique propertyProvenance namedCtx varName
  varDimensions <- checkUserVariableType binder
  return varDimensions

checkUserVariableNameIsUnique ::
  (MonadBackend m) =>
  DeclProvenance ->
  NamedBoundCtx ->
  Name ->
  m ()
checkUserVariableNameIsUnique propertyProvenance namedCtx varName = do
  let isDuplicateName = Just varName `elem` namedCtx
  when isDuplicateName $
    throwError
      [ DuplicateQuantifierNames propertyProvenance varName
      ]

checkUserVariableType ::
  forall m.
  (MonadCreateUserVar m) =>
  UnforcedBinder Builtin ->
  m (Thunk Builtin)
checkUserVariableType binder = do
  forcedType <- forceThunk (typeOf binder)
  case toTypeValue forcedType of
    VTensorType _ dims -> return dims
    _ -> developerError $ "Unexpected quantifier type:" <+> prettyVerbose (typeOf binder)

--------------------------------------------------------------------------------
-- Describing quantified variables

-- | The name of the type of a quantified variable, as it would be written in
-- the specification. Type synonyms, e.g. `Image`, are preserved, as the type
-- of the binder has not yet been normalised. The type of a variable over a
-- `@tensor` record has already been replaced by its tensor representation, so
-- the name of the record is used instead, including as the type of the
-- elements of a tensor of records.
getQuantifiedVariableTypeName ::
  (MonadReadableNameContext m) =>
  UnforcedBinder Builtin ->
  QuantifierDomain ->
  m Text
getQuantifiedVariableTypeName binder = \case
  TensorDomain -> plainTypeName
  RecordDomain rep -> representationTypeName rep
  where
    plainTypeName = layoutAsText <$> prettyFriendlyInCtx (typeOf binder)
    representationTypeName = \case
      RecordTensor ident _ -> return $ nameOf ident
      PlainTensor {} -> plainTypeName
      TensorOfRecords dims recordRep -> do
        recordTypeName <- representationTypeName recordRep
        return $ "Tensor " <> recordTypeName <> " " <> layoutAsText (pretty dims)
