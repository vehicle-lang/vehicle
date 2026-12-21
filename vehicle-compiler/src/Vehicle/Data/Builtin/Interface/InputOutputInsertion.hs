module Vehicle.Data.Builtin.Interface.InputOutputInsertion
  ( addFunctionAuxiliaryInputOutputConstraints,
  )
where

import Control.Monad.State (MonadState (..), evalStateT, modify)
import Data.Proxy (Proxy (..))
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Core (InstanceConstraintSource (..), InstanceTypeRestrictionOrigin (..), freshInstanceOrigin)
import Vehicle.Compile.Type.Meta.Map (MetaMap (..))
import Vehicle.Compile.Type.Meta.Map qualified as MetaMap
import Vehicle.Compile.Type.Monad
import Vehicle.Data.Builtin.Core
import Vehicle.Data.Builtin.Interface (BuiltinHasStandardData)
import Vehicle.Data.Builtin.Interface.Type (TypableBuiltin)
import Vehicle.Data.Variable.Free.Context (MonadFreeContext (..))

-------------------------------------------------------------------------------
-- Inserting polarity and linearity constraints to capture function application

type MonadIOInsertion builtin m =
  ( MonadTypeChecker builtin m,
    BuiltinHasStandardData builtin,
    TypableBuiltin builtin
  )

-- | Function for inserting function input and output constraints. Traverses
-- the declaration type, replacing linearity and polarity types with fresh
-- meta variables, and then relates the the two by adding a new suitable
-- constraint.
addFunctionAuxiliaryInputOutputConstraints ::
  (MonadIOInsertion builtin m) =>
  (FunctionPosition -> builtin) ->
  CheckingDecl builtin ->
  m (CheckingDecl builtin)
addFunctionAuxiliaryInputOutputConstraints mkConstraint = \case
  DefFunction info@(DefFunctionInfo p ident _ _ typ _)
    | not (isTypeSynonym typ) -> do
        logCompilerSection2 MaxDetail "insertion of input/output constraints" $ do
          t' <- evalStateT (decomposePiType mkConstraint (ident, p) 0 typ) mempty
          return $ DefFunction info {defFunctionType = t'}
  d -> return d

decomposePiType ::
  (MonadIOInsertion builtin m, MonadState (MetaMap (CheckingExpr builtin)) m) =>
  (FunctionPosition -> builtin) ->
  DeclProvenance ->
  Int ->
  CheckingType builtin ->
  m (CheckingType builtin)
decomposePiType mkConstraint declProv@(ident, _) inputNumber = \case
  Pi p' binder res
    | isExplicit binder -> do
        let position = FunctionInput (nameOf ident) inputNumber
        newType <- addFunctionConstraint (mkConstraint position) declProv position (typeOf binder)
        let newBinder = replaceBinderType newType binder
        newBody <- decomposePiType mkConstraint declProv (inputNumber + 1) res
        return $ Pi p' newBinder newBody
    | otherwise -> do
        Pi p' binder <$> decomposePiType mkConstraint declProv inputNumber res
  outputType -> do
    -- Reset the state to empty
    modify (const mempty)
    let position = FunctionOutput (nameOf ident)
    addFunctionConstraint (mkConstraint position) declProv position outputType

addFunctionConstraint ::
  forall builtin m.
  (MonadIOInsertion builtin m, MonadState (MetaMap (CheckingExpr builtin)) m) =>
  builtin ->
  DeclProvenance ->
  FunctionPosition ->
  CheckingExpr builtin ->
  m (CheckingExpr builtin)
addFunctionConstraint constraint declProv@(_, declP) position existingExpr = do
  let p = provenanceOf existingExpr
  newExpr <- case existingExpr of
    Meta _ metaID -> do
      existingSubsitutions <- get
      case MetaMap.lookup metaID existingSubsitutions of
        Nothing -> do
          meta <- freshMetaExpr p (TypeUniverse p 0) Relevant mempty
          modify (MetaMap.insert metaID meta)
          return meta
        Just existingMeta -> return existingMeta
    _ -> freshMetaExpr p (TypeUniverse p 0) Relevant mempty

  let constraintArgs = case position of
        FunctionInput {} -> [newExpr, existingExpr]
        FunctionOutput {} -> [existingExpr, newExpr]
  let tcExpr = App (Builtin declP constraint) (explicit <$> constraintArgs)

  freeEnv <- getFreeCtx (Proxy @builtin)
  let declSort = developerError "function IO constraints should never fail"
  let origin = freshInstanceOrigin $ InstanceTypeRestrictionOrigin $ TypeRestrictionOrigin freeEnv declProv declSort existingExpr
  _ <- createFreshInstanceConstraint True mempty declP origin Irrelevant tcExpr

  return newExpr
