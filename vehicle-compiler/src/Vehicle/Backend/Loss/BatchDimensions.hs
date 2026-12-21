module Vehicle.Backend.Loss.BatchDimensions
  ( makeBatchDimensionsExplicit,
  )
where

import Control.Monad.Identity (Identity (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (mapMaybe)
import Data.Void (Void)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendly)
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.Interface

-- | Adds the batch dimensions that the networks were declared to have to their
-- types, and adapts every use of the networks to match. For example given:
--
--    @network(batchDims=1)
--    f : Tensor Real [2] -> Tensor Real [3]
--
-- then the type of `f` becomes `Tensor Real [1, 2] -> Tensor Real [1, 3]`
-- and `f x` becomes `f [x] ! 0`. This means that the implementations passed to
-- the loss functions are called with the batch dimensions that they expect.
--
-- Assumes that type synonyms and `@tensor` records have been erased.
makeBatchDimensionsExplicit ::
  (MonadLogger m) =>
  Prog Builtin ->
  m (Prog Builtin)
makeBatchDimensionsExplicit (Main decls) =
  logCompilerSection2 MinDetail "making batch dimensions explicit" $ do
    let networks = Map.fromList $ mapMaybe findBatchedNetwork decls
    let result = Main $ fmap (addBatchDimensionsToDecl networks) decls
    logDebug MidDetail $ prettyFriendly result
    return result

--------------------------------------------------------------------------------
-- Batched networks

-- | A network that was declared to have at least one batch dimension.
data BatchedNetwork = BatchedNetwork
  { numBatchDims :: Int,
    -- | The types of the input and output, without the batch dimensions.
    inputType :: TensorType,
    outputType :: TensorType
  }

findBatchedNetwork :: Decl Builtin -> Maybe (Identifier, BatchedNetwork)
findBatchedNetwork = \case
  DefNetwork (DefNetworkInfo _ ident (Just numBatchDims) typ)
    | numBatchDims > 0 -> case typ of
        Pi _ binder result
          | Just inputType <- getExpr accessTensorType (typeOf binder),
            -- The output type cannot depend on the input, so the value substituted is irrelevant.
            Just outputType <- getExpr accessTensorType (typeOf binder `substDBInto` result) ->
              Just (ident, BatchedNetwork {..})
        _ ->
          -- Networks with multiple inputs or outputs are rejected by the loss type system.
          developerError $ "Unexpected type of network" <+> quotePretty ident
  _ -> Nothing

addBatchDimensionsToDecl :: Map Identifier BatchedNetwork -> Decl Builtin -> Decl Builtin
addBatchDimensionsToDecl networks decl = case decl of
  DefNetwork (DefNetworkInfo p ident _ _)
    | Just network <- Map.lookup ident networks ->
        -- The batch dimensions are now part of the type, so there are no additional ones.
        DefNetwork (DefNetworkInfo p ident (Just 0) (batchedNetworkType p network))
  _ -> fmap (runIdentity . traverseFreeVarsM (const id) updateFreeVar) decl
  where
    updateFreeVar :: FreeVarUpdate Identity Void Void Builtin
    updateFreeVar recGo p ident args = do
      newArgs <- traverse (traverse recGo) args
      return $ case Map.lookup ident networks of
        Nothing -> normAppList (FreeVar p ident) newArgs
        Just network -> updateNetworkUse p ident network newArgs

batchedNetworkType :: Provenance -> BatchedNetwork -> Expr Builtin
batchedNetworkType p BatchedNetwork {..} =
  Pi p (mkExplicitBinder (batchedType inputType) Nothing) (batchedType outputType)
  where
    batchedType typ = fromTensorType (iterate addBatchDim typ !! numBatchDims)

-- | Adapts a use of the network, given the arguments it is applied to.
updateNetworkUse :: Provenance -> Identifier -> BatchedNetwork -> [Arg Builtin] -> Expr Builtin
updateNetworkUse p ident BatchedNetwork {..} = \case
  [input] -> applyToUnbatched (argExpr input)
  -- The network is passed to a function rather than being applied, so `f` becomes
  -- `\x -> f [x] ! 0`.
  args -> do
    let binder = mkExplicitBinder (fromTensorType inputType) (Just (p, "x"))
    normAppList (Lam p binder (applyToUnbatched (BoundVar p 0))) args
  where
    applyToUnbatched :: Expr Builtin -> Expr Builtin
    applyToUnbatched input = do
      let batchedInput = wrapInBatch numBatchDims inputType input
      let batchedOutput = normAppList (FreeVar p ident) [explicit batchedInput]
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
