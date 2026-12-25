module Vehicle.Backend.Loss.NetworkCalls
  ( makeNetworkCallsExplicit,
  )
where

import Control.Monad.Identity (Identity (..))
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Void (Void)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendly)
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.Interface

-- | Changes the types of the networks, and adapts every use of them to match,
-- so that the implementations passed to the loss functions are called in the
-- way they expect:
--
-- * The batch dimensions that the networks were declared to have are added.
--   For example given:
--
--      network f:
--        batchDimensions = 1
--        input x:
--          type = Tensor Real [2]
--        output y:
--          type = Tensor Real [3]
--
--   then the type of `f` becomes `Tensor Real [1, 2] -> Tensor Real [1, 3]`
--   and `f x` becomes `f [x] ! 0`.
--
-- * A network with several inputs, i.e. whose input type is a record, takes
--   each field of the record as a separate argument, in the order in which
--   they are declared. For example given:
--
--      network g:
--        input a:
--          type = Tensor Real [2]
--        input b:
--          type = Tensor Real [3]
--        output y:
--          type = Tensor Real [1]
--
--   then the type of `g` becomes `Tensor Real [2] -> Tensor Real [3] -> Tensor Real [1]`
--   and `g r` becomes `let x = r in g x.a x.b`.
--
-- Networks with several outputs, i.e. whose output type is a record, are left
-- unchanged, as there is no agreed way to call them. The loss backends reject
-- them beforehand, and the witness predicates cannot be evaluated if they use
-- one.
--
-- Assumes that type synonyms and tensor records have been erased.
makeNetworkCallsExplicit ::
  (MonadLogger m) =>
  Prog Builtin ->
  m (Prog Builtin)
makeNetworkCallsExplicit (Main decls) =
  logCompilerSection2 MinDetail "making network calls explicit" $ do
    let records = Map.fromList [(ident, fields) | DefRecord (DefRecordInfo _ ident _ _ fields _) <- decls]
    let networks = Map.fromList $ mapMaybe (findAdaptedNetwork records) decls
    let result = Main $ fmap (adaptNetworksInDecl networks) decls
    logDebug MidDetail $ prettyFriendly result
    return result

--------------------------------------------------------------------------------
-- Adapted networks

-- | A network whose type and uses need to be changed, as it was declared to
-- have at least one batch dimension or has several inputs.
data AdaptedNetwork = AdaptedNetwork
  { numBatchDims :: Int,
    -- | The types of the inputs and output, without the batch dimensions.
    inputType :: NetworkInputType,
    outputType :: TensorType
  }

-- | The type of the input of a network.
data NetworkInputType
  = -- | A single tensor.
    SingleInput TensorType
  | -- | A record with a tensor for each of the inputs, in order.
    MultipleInputs (Type Builtin) (NonEmpty (FieldName, TensorType))

fromNetworkInputType :: NetworkInputType -> Type Builtin
fromNetworkInputType = \case
  SingleInput typ -> fromTensorType typ
  MultipleInputs recordType _ -> recordType

inputTensorTypes :: NetworkInputType -> NonEmpty TensorType
inputTensorTypes = \case
  SingleInput typ -> typ :| []
  MultipleInputs _ fields -> fmap snd fields

findAdaptedNetwork :: Map Identifier (RecordFields Builtin) -> Decl Builtin -> Maybe (Identifier, AdaptedNetwork)
findAdaptedNetwork records = \case
  DefNetwork (DefNetworkInfo _ ident declaredBatchDims _ typ) -> case typ of
    Pi _ binder result -> do
      let numBatchDims = fromMaybe 0 declaredBatchDims
      let inputType = networkInputType (typeOf binder)
      -- The output type cannot depend on the input, so the value substituted
      -- is irrelevant. It is not a tensor if the network has several outputs.
      outputType <- getExpr accessTensorType (typeOf binder `substDBInto` result)
      let network = AdaptedNetwork {..}
      case inputType of
        SingleInput {} | numBatchDims == 0 -> Nothing
        _ -> Just (ident, network)
    _ -> malformedType
    where
      malformedType :: a
      malformedType = developerError $ "Unexpected type of network" <+> quotePretty ident

      tensorType :: Type Builtin -> TensorType
      tensorType = fromMaybe malformedType . getExpr accessTensorType

      networkInputType :: Type Builtin -> NetworkInputType
      networkInputType ioType = case getExpr accessTensorType ioType of
        Just tensorInputType -> SingleInput tensorInputType
        Nothing -> case toHead ioType of
          (FreeVar _ recordIdent, _)
            | Just fields <- Map.lookup recordIdent records,
              Just nonEmptyFields <- NonEmpty.nonEmpty fields ->
                MultipleInputs ioType (fmap (fmap tensorType) nonEmptyFields)
          _ -> malformedType
  DefPostulate {} -> Nothing
  DefDataset {} -> Nothing
  DefParameter {} -> Nothing
  DefFunction {} -> Nothing
  DefRecord {} -> Nothing
  DefEnum {} -> Nothing

adaptNetworksInDecl :: Map Identifier AdaptedNetwork -> Decl Builtin -> Decl Builtin
adaptNetworksInDecl networks decl = case decl of
  DefNetwork (DefNetworkInfo p ident _ encoding _)
    | Just network <- Map.lookup ident networks ->
        -- The batch dimensions are now part of the type, so there are no additional ones.
        DefNetwork (DefNetworkInfo p ident (Just 0) encoding (adaptedNetworkType p network))
  _ -> fmap (runIdentity . traverseFreeVarsM (const id) updateFreeVar) decl
  where
    updateFreeVar :: FreeVarUpdate Identity Void Void Builtin
    updateFreeVar recGo p ident args = do
      newArgs <- traverse (traverse recGo) args
      return $ case Map.lookup ident networks of
        Nothing -> normAppList (FreeVar p ident) newArgs
        Just network -> updateNetworkUse p ident network newArgs

-- | The type of the network, which takes each of its inputs as a separate argument.
-- The types of the inputs and output are closed, so need no lifting under the binders.
adaptedNetworkType :: Provenance -> AdaptedNetwork -> Expr Builtin
adaptedNetworkType p AdaptedNetwork {..} =
  foldr (Pi p . flip mkExplicitBinder Nothing) (batchedType outputType) (fmap batchedType (inputTensorTypes inputType))
  where
    batchedType typ = fromTensorType (iterate addBatchDim typ !! numBatchDims)

-- | Adapts a use of the network, given the arguments it is applied to.
updateNetworkUse :: Provenance -> Identifier -> AdaptedNetwork -> [Arg Builtin] -> Expr Builtin
updateNetworkUse p ident AdaptedNetwork {..} = \case
  [input] -> applyToInput (argExpr input)
  -- The network is passed to a function rather than being applied, so `f` becomes
  -- e.g. `\x -> f [x] ! 0`.
  args -> do
    let binder = mkExplicitBinder (fromNetworkInputType inputType) (Just (p, "x"))
    normAppList (Lam p binder (applyToInput (BoundVar p 0))) args
  where
    applyToInput :: Expr Builtin -> Expr Builtin
    applyToInput input = case inputType of
      SingleInput typ -> applyToTensors [(typ, input)]
      -- The record is bound to a variable so that it is not duplicated.
      MultipleInputs recordType fields -> do
        let binder = mkExplicitBinder recordType (Just (p, "x"))
        let field (fieldName, typ) = (typ, RecordProj p recordType (BoundVar p 0) fieldName)
        Let p input binder (applyToTensors (fmap field (NonEmpty.toList fields)))

    applyToTensors :: [(TensorType, Expr Builtin)] -> Expr Builtin
    applyToTensors inputs = do
      let batchedInputs = [explicit (wrapInBatch numBatchDims typ x) | (typ, x) <- inputs]
      let batchedOutput = normAppList (FreeVar p ident) batchedInputs
      unwrapFromBatch numBatchDims outputType batchedOutput

--------------------------------------------------------------------------------
-- Batched tensors

-- | A tensor type, i.e. the type of its elements and its dimensions.
type TensorType = TensorTypeArgs (Expr Builtin)

fromTensorType :: TensorType -> Expr Builtin
fromTensorType (TensorTypeArgs tElem dims) = ITensorType tElem dims

-- | Every batch contains a single tensor.
batchSize :: Expr Builtin
batchSize = INatLiteral 1

addBatchDim :: TensorType -> TensorType
addBatchDim (TensorTypeArgs tElem dims) =
  TensorTypeArgs tElem (IDimCons batchSize dims)

-- | Adds the given number of batch dimensions to a tensor of the given type,
-- e.g. for 2 dimensions `x` becomes `[[x]]`.
wrapInBatch :: Int -> TensorType -> Expr Builtin -> Expr Builtin
wrapInBatch 0 _ tensor = tensor
wrapInBatch n typ@(TensorTypeArgs tElem dims) tensor = do
  let singletonBatch = mkExpr accessStackTensor (StackTensorArgs tElem batchSize dims [tensor])
  wrapInBatch (n - 1) (addBatchDim typ) singletonBatch

-- | The inverse of `wrapInBatch`, where the type is that of the resulting tensor,
-- e.g. for 2 dimensions `y` becomes `y ! 0 ! 0`.
unwrapFromBatch :: Int -> TensorType -> Expr Builtin -> Expr Builtin
unwrapFromBatch 0 _ batch = batch
unwrapFromBatch n typ@(TensorTypeArgs tElem dims) batch = do
  let singletonBatch = unwrapFromBatch (n - 1) (addBatchDim typ) batch
  mkExpr accessAtTensor (AtTensorArgs tElem batchSize dims singletonBatch (IIndexLiteral 0 batchSize))
