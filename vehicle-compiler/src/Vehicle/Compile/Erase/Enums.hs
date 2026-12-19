module Vehicle.Compile.Erase.Enums
  ( eraseEnums,
  )
where

import Control.Monad.Identity (Identity (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Void (Void)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendly)
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.DSL (dimNil, indexLit, indexTensorLit, natLit, tIndex, tIndexTensor)
import Vehicle.Data.DSL (fromDSL, (.@@@))

-- | Replaces every enum in the program with the type of the indices of its
-- constructors, for the backends that do not support enums natively. For
-- example given:
--
--   enum Colour = Red | Green | Blue
--
-- then:
--
--   * the type `Colour` becomes `Index 3`, and so `Tensor Colour dims`
--     becomes `Tensor (Index 3) dims`,
--   * the constructor `Green` becomes the index `1`, and tensors of
--     constructors become tensors of indices,
--   * the conversions between `Colour` and `Index 3` become the identity.
--
-- The declarations of the enums and of their constructors are removed from
-- the program.
-- In particular the `IsFinite` instance of an enum becomes identical to that
-- of `Index 3`, and so quantifiers over enums become quantifiers over indices.
eraseEnums :: (MonadLogger m) => Prog Builtin -> m (Prog Builtin)
eraseEnums prog@(Main decls)
  | Map.null enumSizes = return prog
  | otherwise =
      logCompilerSection2 MinDetail "elimination of enums" $ do
        let result = Main $ fmap (fmap eraseEnumsInExpr) (filter (not . isErasedDecl) decls)
        logDebug MidDetail $ prettyFriendly result
        return result
  where
    enums :: [Enumeration]
    enums = [Enumeration ident (fmap snd constructors) | DefEnum _ ident constructors _ <- decls]

    enumSizes :: Map Identifier Int
    enumSizes = Map.fromList [(enumIdentifier e, enumSize e) | e <- enums]

    -- The size of the enum, and the index of the constructor.
    constructorIndices :: Map Identifier (Int, Int)
    constructorIndices =
      Map.fromList
        [ (Identifier (modulePath (enumIdentifier e)) c, (enumSize e, i))
          | e <- enums,
            (c, i) <- zip (enumConstructors e) [0 ..]
        ]

    isErasedDecl :: Decl Builtin -> Bool
    isErasedDecl d = isEnumDecl d || isEnumConstructorDecl d
      where
        isEnumDecl = \case
          DefEnum {} -> True
          _ -> False

    eraseEnumsInExpr :: Expr Builtin -> Expr Builtin
    eraseEnumsInExpr expr =
      runIdentity $
        traverseBuiltinsM eraseEnumBuiltin
          =<< traverseFreeVarsM (\_ r -> r) eraseEnumType expr

    -- Replaces enum types and references to constructors.
    eraseEnumType :: FreeVarUpdate Identity Void Void Builtin
    eraseEnumType recGo p ident args = do
      args' <- traverse (traverse recGo) args
      return $ case (Map.lookup ident enumSizes, Map.lookup ident constructorIndices) of
        (Just size, _) -> normAppList (indexType p size) args'
        (_, Just (size, i)) -> normAppList (indexLiteral p size i) args'
        _ -> normAppList (FreeVar p ident) args'

    eraseEnumBuiltin :: BuiltinUpdate Identity Void Void Builtin Builtin
    eraseEnumBuiltin p b args = return $ case b of
      BuiltinType (EnumType e) ->
        normAppList (fromDSL p $ tIndex (natLit (enumSize e))) args
      BuiltinConstructor (EnumTensorLiteral e t) ->
        normAppList (fromDSL p $ indexTensorLit t .@@@ [natLit (enumSize e)]) args
      BuiltinFunction (EnumToIndex e) -> identity p (enumSize e) args
      BuiltinFunction (EnumFromIndex e) -> identity p (enumSize e) args
      _ -> normAppList (Builtin p b) args

-- | The identity function on `Index n` applied to the provided arguments.
identity :: Provenance -> Int -> [Arg Builtin] -> Expr Builtin
identity p size = \case
  arg : args -> normAppList (argExpr arg) args
  [] -> Lam p (mkExplicitBinder (indexType p size) (Just (p, "i"))) (BoundVar p 0)

indexType :: Provenance -> Int -> Expr Builtin
indexType p size = fromDSL p $ tIndexTensor (natLit size) dimNil

indexLiteral :: Provenance -> Int -> Int -> Expr Builtin
indexLiteral p size i = fromDSL p $ indexLit i .@@@ [natLit size]
