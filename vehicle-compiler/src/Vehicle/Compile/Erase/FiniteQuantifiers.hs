module Vehicle.Compile.Erase.FiniteQuantifiers
  ( expandFiniteQuantifiers,
    expandFiniteQuantifiersInExpr,
  )
where

import Data.Functor.Identity (Identity (..))
import Vehicle.Compile.Normalise.Evaluate.Tensor (quantifyFiniteTensorStep)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyExternal)
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.Interface
import Vehicle.Data.DSL (fromDSL, toDSL)

-- | Expands every quantifier over the tensors of a finite type whose shape is
-- known (see `quantifyFiniteTensorStep`). This is for the passes that
-- work on the program without normalising it and cannot handle these
-- quantifiers, e.g. the loss type system. It should be run after the derived
-- builtins have been erased, as the quantifiers come from the definitions of
-- the quantifiers over finite types in the standard library.
expandFiniteQuantifiers :: (MonadLogger m) => Prog Builtin -> m (Prog Builtin)
expandFiniteQuantifiers prog =
  logCompilerSection2 MidDetail "expansion of quantifiers over finite types" $ do
    let result = fmap expandFiniteQuantifiersInExpr prog
    logCompilerPassOutput $ prettyExternal result
    return result

-- | Expands every quantifier over the tensors of a finite type in the
-- expression whose dimensions are known.
expandFiniteQuantifiersInExpr :: Expr Builtin -> Expr Builtin
expandFiniteQuantifiersInExpr = runIdentity . traverseBuiltinsM (\p b args -> return $ expand p b args)
  where
    expand :: Provenance -> Builtin -> [Arg Builtin] -> Expr Builtin
    expand p b args = case b of
      BuiltinFunction (QuantifyFiniteTensor q)
        | Just (QuantifyFiniteTensorArgs t n ds fromIndex f) <- getExpr accessSpine args,
          Just outerDim <- literalOuterDim ds -> do
            let step = quantifyFiniteTensorStep q (fmap (fmap toDSL) outerDim) (toDSL t) (toDSL n) (toDSL fromIndex) (toDSL f)
            -- The step contains quantifiers over the rows, which are expanded in turn.
            expandFiniteQuantifiersInExpr (fromDSL p step)
      _ -> normAppList (Builtin p b) args

    -- The outermost dimension, if it is a literal, and the remaining
    -- dimensions, or `Nothing` within if the rank is zero.
    literalOuterDim :: Expr Builtin -> Maybe (Maybe (Int, Expr Builtin))
    literalOuterDim = \case
      IDimNil -> Just Nothing
      IDimCons (INatLiteral rows) rowDims -> Just (Just (rows, rowDims))
      _ -> Nothing
