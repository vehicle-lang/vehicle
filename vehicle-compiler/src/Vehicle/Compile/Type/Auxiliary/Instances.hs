-- | Generation of the type-class instances of the types declared by the user.
module Vehicle.Compile.Type.Auxiliary.Instances
  ( createInstance,
  )
where

import Vehicle.Compile.Prelude

-- | Creates an instance of a type-class for a declared type. The type of the
-- instance and its methods are beneath the provided binders.
createInstance ::
  Provenance ->
  -- | The kind of the declared type, which prefixes the name of the instance.
  Name ->
  -- | The declared type.
  Identifier ->
  -- | The type-class.
  Identifier ->
  ScopedTelescope builtin ->
  ScopedType builtin ->
  [(Name, ScopedExpr builtin)] ->
  ScopedDecl builtin
createInstance p typeKind typeIdent classIdent binders instanceType methods = do
  let instanceName = typeKind <> nameOf typeIdent <> nameOf classIdent
  let instanceIdent = Identifier (modulePath typeIdent) instanceName
  let fields = [(FieldName p name, method) | (name, method) <- methods]
  let declType = foldr (Pi p) instanceType binders
  let body = foldr (Lam p) (Record p instanceType fields) binders
  DefFunction (DefFunctionInfo p instanceIdent (FunctionDecl (Just (AnnInstance Nothing))) (length binders) declType body)
