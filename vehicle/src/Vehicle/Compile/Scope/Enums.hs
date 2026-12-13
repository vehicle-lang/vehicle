-- | Generation of the auxiliary declarations of an enum, i.e. its constructors
-- and the instances that allow it to be compared and quantified over.
module Vehicle.Compile.Scope.Enums
  ( generateBuiltinAuxiliaryEnumDefinitions,
  )
where

import Data.Text qualified as Text
import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Core.StdlibTypeClassOp
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Libraries.Stdlib (hasEqIdent, hasQuantifierIdent, isFiniteIdent)

-- | For an enum declaration of the form:
--
--    enum Colour = Red | Green | Blue
--
-- generates the declarations:
--
--    Red : Colour
--    Red = <EnumLiteral Colour 0>
--    ... (and similarly for `Green` and `Blue`)
--
--    @instance
--    enumColourIsFinite : IsFinite Colour 3
--    enumColourIsFinite =
--      { toIndex = <EnumToIndex Colour>
--      , fromIndex = <EnumFromIndex Colour>
--      }
--
--    @instance
--    enumColourHasEq : HasEq Colour Colour
--    enumColourHasEq =
--      { eqTC = \x y -> compareIndexEq (toIndex x) (toIndex y)
--      , neTC = \x y -> compareIndexNe (toIndex x) (toIndex y)
--      }
--
--    @instance
--    enumColourHasQuantifier : HasQuantifier Colour
--    enumColourHasQuantifier =
--      { forallTC = forallFinite
--      , existsTC = existsFinite
--      }
--
-- Enums are deliberately not ordered, and so have no `HasOrder` instance.
-- They are quantified over using their `IsFinite` instance, in the same way as
-- the other finite types.
generateBuiltinAuxiliaryEnumDefinitions ::
  (MonadLogger m) =>
  Provenance ->
  Identifier ->
  [(Provenance, Name)] ->
  m [Decl Builtin]
generateBuiltinAuxiliaryEnumDefinitions p ident constructors = do
  let enum = Enumeration ident (fmap snd constructors)
  return $
    zipWith (createConstructor enum) constructors [0 ..]
      <> [ createIsFiniteInstance p enum,
           createHasEqInstance p enum,
           createHasQuantifierInstance p enum
         ]

createConstructor :: Enumeration -> (Provenance, Name) -> Int -> Decl Builtin
createConstructor enum (p, name) i = do
  let constructorIdent = Identifier (modulePath (enumIdentifier enum)) name
  let body = Builtin p (BuiltinConstructor (EnumLiteral enum i))
  DefFunction p constructorIdent EnumConstructorDecl (enumType p enum) body

createIsFiniteInstance :: Provenance -> Enumeration -> Decl Builtin
createIsFiniteInstance p enum = do
  let size = Builtin p (BuiltinConstructor (NatLiteral (enumSize enum)))
  let instanceType = normAppList (FreeVar p isFiniteIdent) [explicit (enumType p enum), explicit size]
  let methods =
        [ (stdlibTypeClassOpName ToIndexTC, Builtin p (BuiltinFunction (EnumToIndex enum))),
          (stdlibTypeClassOpName FromIndexTC, Builtin p (BuiltinFunction (EnumFromIndex enum)))
        ]
  createInstance p enum "IsFinite" instanceType methods

createHasEqInstance :: Provenance -> Enumeration -> Decl Builtin
createHasEqInstance p enum = do
  let t = enumType p enum
  let instanceType = normAppList (FreeVar p hasEqIdent) [explicit t, explicit t]
  let toIndex e = normAppList (Builtin p (BuiltinFunction (EnumToIndex enum))) [explicit e]
  let method op = do
        let lhs = mkExplicitBinder t (Just (p, "x"))
        let rhs = mkExplicitBinder t (Just (p, "y"))
        let comparison = Builtin p (BuiltinFunction (CompareIndex op))
        let body = normAppList comparison [explicit (toIndex (BoundVar p 1)), explicit (toIndex (BoundVar p 0))]
        (stdlibTypeClassOpName (ComparisonTC op), Lam p lhs (Lam p rhs body))
  createInstance p enum "HasEq" instanceType [method Eq, method Ne]

createHasQuantifierInstance :: Provenance -> Enumeration -> Decl Builtin
createHasQuantifierInstance p enum = do
  let instanceType = normAppList (FreeVar p hasQuantifierIdent) [explicit (enumType p enum)]
  let method q = (stdlibTypeClassOpName (QuantifierTC q), Builtin p (DerivedFunction (QuantifyFinite q)))
  createInstance p enum "HasQuantifier" instanceType [method Forall, method Exists]

createInstance :: Provenance -> Enumeration -> Name -> Type Builtin -> [(Name, Expr Builtin)] -> Decl Builtin
createInstance p enum className instanceType methods = do
  let enumIdent = enumIdentifier enum
  let instanceName = Text.pack "enum" <> nameOf enumIdent <> className
  let instanceIdent = Identifier (modulePath enumIdent) instanceName
  let fields = [(FieldName p name, method) | (name, method) <- methods]
  let body = Record p instanceType fields
  DefFunction p instanceIdent (FunctionDecl 0 (Just (AnnInstance Nothing))) instanceType body

enumType :: Provenance -> Enumeration -> Type Builtin
enumType p enum = FreeVar p (enumIdentifier enum)
