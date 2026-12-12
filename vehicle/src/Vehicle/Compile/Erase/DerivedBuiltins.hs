module Vehicle.Compile.Erase.DerivedBuiltins
  ( eraseDerivedBuiltins,
    eraseDerivedBuiltinsInExpr,
    removeDerivedBuiltinDecls,
  )
where

import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Vehicle.Compile.Erase.Instances (eraseStdlibInstanceOps)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyExternal)
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Variable.Free.Context (MonadFreeContext, addDeclToContext, getDeclEntry, runFreshFreeContextT)

-- | Replaces every application of a derived builtin (e.g. `forallIndex`) with
-- its definition in the standard library applied to its arguments. This is
-- for the backends and type systems that cannot handle the derived builtins
-- natively. As derived builtins are only ever referred to
-- as builtins, their definitions are unused afterwards and so are removed.
eraseDerivedBuiltins :: (MonadLogger m) => Prog Builtin -> m (Prog Builtin)
eraseDerivedBuiltins (Main decls) =
  logCompilerSection2 MidDetail "unfolding of derived builtins" $ do
    result <- runFreshFreeContextT (Proxy @Builtin) (Main <$> go decls)
    logCompilerPassOutput $ prettyExternal result
    return result
  where
    go = \case
      [] -> return []
      d : ds -> do
        d' <- traverse eraseDerivedBuiltinsInExpr d
        ds' <- addDeclToContext d' $ go ds
        return $ if isDerivedBuiltinDecl d' then ds' else d' : ds'

-- | Replaces every application of a derived builtin in the expression with its
-- definition, which must be in the free context.
eraseDerivedBuiltinsInExpr :: (MonadLogger m, MonadFreeContext Builtin m) => Expr Builtin -> m (Expr Builtin)
eraseDerivedBuiltinsInExpr = traverseBuiltinsM $ \p b args -> case b of
  DerivedFunction f -> do
    decl <- getDeclEntry (Proxy @Builtin) (identifierOf f)
    case decl of
      -- The definition may itself use other derived builtins, and the
      -- operations of standard library type-classes in the
      -- quantifiers over finite types), whose instances are now known.
      DefFunction _ _ _ _ definition -> do
        unfolded <- eraseStdlibInstanceOps (substArgs definition args)
        eraseDerivedBuiltinsInExpr unfolded
      _ -> developerError $ "Unexpected declaration of derived builtin" <+> quotePretty f
  _ -> return $ normAppList (Builtin p b) args

-- | Whether the declaration is the definition of a derived builtin.
isDerivedBuiltinDecl :: Decl builtin -> Bool
isDerivedBuiltinDecl d = identifierOf d `Set.member` derivedBuiltinIdentifiers

derivedBuiltinIdentifiers :: Set Identifier
derivedBuiltinIdentifiers = Set.fromList $ fmap identifierOf (enumerate @DerivedFunction)

-- | Removes the definitions of the derived builtins, for the backends and type
-- systems that handle the derived builtins natively.
removeDerivedBuiltinDecls :: Prog builtin -> Prog builtin
removeDerivedBuiltinDecls (Main decls) = Main $ filter (not . isDerivedBuiltinDecl) decls
