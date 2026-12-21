module Vehicle.Data.Variable.Free.Context
  ( module X,
    addDeclToContext,
    getRecordFields,
    getInstanceRecordType,
    recordOfType,
    getRecordProvenance,
    getTensorisableRecordFields,
    getInstantiatedRecordFields,
    traverseProgDecls,
    isFunctionWhoseReturnType,
  )
where

import Data.Bifunctor (Bifunctor (..))
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Proxy (Proxy (..))
import Vehicle.Compile.Normalise.Core (NormalisableBuiltin)
import Vehicle.Compile.Normalise.Force (forceThunk)
import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Interface.Print (ConvertableBuiltin (..), PrintableBuiltin)
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Variable.Bound.Context.Name (NameBoundContextT, runFreshNameBoundContextT)
import Vehicle.Data.Variable.Bound.Context.Name.Class (MonadNameContext (..), getBinderDepth)
import Vehicle.Data.Variable.Free.Context.Class as X
import Vehicle.Data.Variable.Free.Context.Core as X
import Vehicle.Data.Variable.Free.Context.Instance as X

addDeclToContext ::
  (MonadFreeContext builtin m) =>
  Decl builtin ->
  m a ->
  m a
addDeclToContext = addDeclEntryToContext

getRecordFields ::
  (MonadFreeContext builtin m) =>
  Proxy builtin ->
  Identifier ->
  m (GenericRecordFields (Type builtin))
getRecordFields proxy ident = do
  decl <- getDeclEntry proxy ident
  case decl of
    DefRecord info -> return (defRecordFields info)
    _ -> developerError "Record declaration is not of expected format."

-- | The record (if any) that an instance with the provided type is an
-- instance for, e.g. `Point` for `{{HasQuantifier Real}} -> HasQuantifier Point`.
-- The record is the first explicit argument of the type class (see
-- `recordOfType`).
getInstanceRecordType ::
  forall hole meta builtin m.
  (MonadFreeContext builtin m) =>
  GenericExpr hole meta builtin ->
  m (Maybe Identifier)
getInstanceRecordType = \case
  Pi _ _ body -> getInstanceRecordType body
  App _ args
    | arg : _ <- filter isExplicit (NonEmpty.toList args) ->
        case recordOfType (argExpr arg) of
          Just (ident, _) -> do
            decl <- getDeclEntry (Proxy @builtin) ident
            return $ case decl of
              DefRecord {} -> Just ident
              _ -> Nothing
          Nothing -> return Nothing
  _ -> return Nothing

-- | The record that the type is the type of, if any, along with the
-- arguments of the record's parameters. The type of a record is the record
-- applied to these arguments, except that the name of a `@tensor` record,
-- which has no parameters, is scoped as the type of its tensors of rank zero.
-- The type of tensors is the application of a builtin (which need not be the
-- standard one, e.g. it is a type-class operation in the decidability type
-- system) to the type of the elements. Note that a free variable at the head
-- of the type is not checked to be a record.
recordOfType ::
  forall hole meta builtin.
  (PrintableBuiltin builtin) =>
  GenericExpr hole meta builtin ->
  Maybe (Identifier, [GenericArg (GenericExpr hole meta builtin)])
recordOfType expr = case toHead expr of
  (FreeVar _ ident, args) -> Just (ident, args)
  (Builtin {}, args)
    | tElem : _ <- filter isExplicit args,
      (Builtin p b, _) <- toHead (argExpr tElem),
      Builtin _ (BuiltinType (TensorRecordType ident)) <- convertBuiltin @builtin @Builtin @hole @meta p b ->
        Just (ident, [])
  _ -> Nothing

getTensorisableRecordFields ::
  (MonadFreeContext Builtin m) =>
  Identifier ->
  m (NonEmpty (Name, Type Builtin))
getTensorisableRecordFields ident = do
  decl <- getDeclEntry (Proxy @Builtin) ident
  let fields = getRecordFieldsFromDecl decl

  case NonEmpty.nonEmpty fields of
    Just nonEmptyFields -> return $ fmap (first nameOf) nonEmptyFields
    Nothing -> developerError "Record contains no fields when fields are expected"

-- | The fields of the record applied to the provided type arguments, in the
-- order in which they are declared. The type of each field is instantiated
-- with the type arguments.
getInstantiatedRecordFields ::
  (MonadFreeContext Builtin m) =>
  Identifier ->
  UnforcedSpine Builtin ->
  m [(Name, UnforcedType Builtin)]
getInstantiatedRecordFields ident typeArgs = do
  decl <- getDeclEntry (Proxy @Builtin) ident
  case decl of
    DefRecord (DefRecordInfo _ _ _ telescope fields _)
      | length telescope == length typeArgs -> do
          -- The types of the fields may refer to the record's type parameters.
          let extendEnv env (binder, arg) = extendEnvWithDefined (argExpr arg) binder env
          let env = foldl extendEnv emptyBoundEnv (zip telescope typeArgs)
          return [(nameOf field, Unforced env fieldType) | (field, fieldType) <- fields]
    _ -> developerError $ "Unexpected application of record" <+> quotePretty ident

getRecordProvenance ::
  (MonadFreeContext Builtin m) =>
  Identifier ->
  m Provenance
getRecordProvenance ident = do
  decl <- getDeclEntry (Proxy @Builtin) ident
  case decl of
    DefRecord info -> return (defRecordProvenance info)
    _ -> developerError "Record declaration is not of expected format."

traverseProgDecls ::
  forall builtin1 builtin2 m.
  (MonadLogger m, PrintableBuiltin builtin1) =>
  Prog builtin1 ->
  (Decl builtin1 -> FreeContextT builtin1 m (Maybe (Decl builtin2))) ->
  m (Prog builtin2)
traverseProgDecls (Main decls) f = do
  us <- runFreshFreeContextT (Proxy @builtin1) $ go decls
  return $ Main us
  where
    go :: [Decl builtin1] -> FreeContextT builtin1 m [Decl builtin2]
    go = \case
      [] -> return []
      d : ds -> do
        d' <- f d
        ds' <- addDeclToContext d $ go ds
        return $ maybe ds' (: ds') d'

-- | Is the provided declaration a function whose return type matches the
-- provided predicate?
isFunctionWhoseReturnType ::
  forall builtin m.
  (MonadFreeContext builtin m, NormalisableBuiltin builtin) =>
  (ForcedValue builtin -> Bool) ->
  Decl builtin ->
  m Bool
isFunctionWhoseReturnType predicate decl = case decl of
  DefPostulate {} -> return False
  DefNetwork {} -> return False
  DefDataset {} -> return False
  DefParameter {} -> return False
  DefRecord {} -> return False
  DefEnum {} -> return False
  DefFunction info -> runFreshNameBoundContextT $ go $ Unforced emptyBoundEnv (defFunctionType info)
  where
    go :: Thunk builtin -> NameBoundContextT m Bool
    go t = do
      forcedType <- forceThunk t
      case forcedType of
        VPi binder closure -> do
          lv <- getBinderDepth
          let result = extendClosureWithBound closure binder lv
          addNameToContext binder $ go result
        other -> return $ predicate other
