module Vehicle.Compile.Normalise.Core where

import Vehicle.Data.AST.Expr.Scoped
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Interface.Print
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.Tensor
import Vehicle.Data.Variable.Bound.Context.Name.Class
import Vehicle.Data.Variable.Free.Context.Class
import Vehicle.Prelude
import Vehicle.Prelude.Logging.Class

data BuiltinEvaluationResult thunk builtin
  = -- The builtin was evaluated and was reduced to a simpler form.
    Evaluated (thunk builtin)
  | -- The builtin could not be evaluated.
    Unevaluable

type EvalBuiltinFn meta builtin args m =
  ( MonadLogger m,
    MonadReadableNameContext m,
    NormalisableExpr (GenericForcedValue meta) (GenericThunk meta) builtin m,
    HasBuiltinConstructor (GenericForcedValue meta) (GenericThunk meta),
    HasLambdaConstructor (GenericForcedValue meta) (GenericThunk meta) (GenericClosure meta)
  ) =>
  args (GenericThunk meta builtin) ->
  m (BuiltinEvaluationResult (GenericThunk meta) builtin)

data EvalScheme meta builtin m
  = forall args. (IsArgs args) => Eval (EvalBuiltinFn meta builtin args m)
  | Derived Identifier
  | TypeClassOperation
  | None

class (Monad m, HasBuiltinConstructor expr thunk, Show (expr builtin)) => NormalisableExpr expr thunk builtin m | thunk -> expr where
  force :: thunk builtin -> m (expr builtin)
  forceApp :: thunk builtin -> [GenericArg (thunk builtin)] -> m (expr builtin)

instance (Monad m, Show builtin) => NormalisableExpr Expr Expr builtin m where
  force = return
  forceApp fun args = return $ normAppList fun args

-- | An accessor for a tensor literal builtin, along with the arguments of the
-- builtin other than its contents (e.g. the size of a tensor of indices). The
-- arguments are the same for every sub-tensor of the literal.
data TensorLiteralAccessor expr builtin
  = forall a args. (Eq a) => Wrapper (Accessor (expr builtin) (Tensor a, args))

-- | The accessor for a tensor literal builtin with no arguments.
noArgsLiteral :: Accessor (expr builtin) (Tensor a) -> Accessor (expr builtin) (Tensor a, ())
noArgsLiteral Access {..} =
  Access
    { getExpr = fmap (,()) . getExpr,
      mkExpr = mkExpr . fst
    }

class HasTensorLiterals expr builtin where
  tensorLiterals :: [TensorLiteralAccessor expr builtin]

-- | A type-class for builtins that can be normalised compositionally.
class (PrintableBuiltin builtin) => NormalisableBuiltin builtin where
  evalScheme :: builtin -> EvalScheme meta builtin m
  isCast :: (MonadLogger m) => Provenance -> builtin -> Maybe ([GenericArg (Expr builtin)] -> m (Expr builtin))
  isTypeClassOp :: builtin -> Bool

type MonadNorm builtin m =
  ( MonadLogger m,
    NormalisableBuiltin builtin,
    MonadFreeContext builtin m,
    MonadNameContext m
  )
