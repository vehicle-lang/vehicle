{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Avoid lambda using `infix`" #-}
module Vehicle.Data.DSL
  ( DSL (..),
    DSLExpr (..),
    fromDSL,
    fromDSLAt,
    toDSL,
    type0,
    (~>),
    (.~>),
    (~~>),
    (~~~>),
    (.~~~>),
    (@@),
    (.@@),
    (@@@),
    (.@@@),
    (@@@@),
    (.@@@@),
    explLam,
    implLam,
    instLam,
    naryFunc,
    forAllExpl,
    forAll,
    forAllInstance,
    forAllIrrelevant,
    forAllTypes,
    forAllTypePairs,
    forAllTypeTriples,
    implTypeTripleLam,
    implTypeDoubleLam,
    builtin,
    boundVar,
    freeVar,
  )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromMaybe)
import Vehicle.Data.AST.Expr.Scoped
import Vehicle.Data.Universe
import Vehicle.Data.Variable.Bound.Level.Core
import Vehicle.Prelude
import Prelude hiding (pi)

--------------------------------------------------------------------------------
-- Definition
--------------------------------------------------------------------------------

class DSL expr where
  infixl 4 `app`

  app :: expr -> NonEmpty (Visibility, Relevance, expr) -> expr
  pi :: Maybe Name -> Visibility -> Relevance -> expr -> (expr -> expr) -> expr
  lam :: Name -> Visibility -> Relevance -> expr -> (expr -> expr) -> expr
  recordProj :: expr -> expr -> FieldName -> expr
  record :: expr -> [(FieldName, expr)] -> expr

-- | Expressions built using the DSL.
newtype DSLExpr builtin = DSL
  { unDSL :: Provenance -> Lv -> Expr builtin
  }

-- | Builds the expression. As the DSL cannot construct holes or
-- meta-variables, the result can be used wherever an expression with any type
-- of holes and meta-variables is expected.
fromDSL :: Provenance -> DSLExpr builtin -> GenericExpr hole meta builtin
fromDSL p = fromDSLAt p 0

-- | Builds the expression beneath the provided number of binders, whose
-- variables the expression can refer to using `boundVar`.
fromDSLAt :: Provenance -> Lv -> DSLExpr builtin -> GenericExpr hole meta builtin
fromDSLAt p lv e = weaken $ unDSL e p lv

-- | Embeds a closed expression.
toDSL :: Expr builtin -> DSLExpr builtin
toDSL e = DSL $ \_p l ->
  if l > 0
    then liftDBIndices l e
    else e

boundVar :: Lv -> DSLExpr builtin
boundVar i = DSL $ \p j -> BoundVar p (dbLevelToIndex j i)

freeVar :: Identifier -> DSLExpr builtin
freeVar i = DSL $ \p _j -> FreeVar p i

approxPiForm :: Maybe Name -> Visibility -> BinderDisplayForm
approxPiForm name = \case
  Explicit {} -> BinderDisplayForm OnlyType False
  Implicit {} -> BinderDisplayForm (OnlyName (fromMaybe "_" name) mempty) True
  Instance {} -> BinderDisplayForm OnlyType False

instance DSL (DSLExpr builtin) where
  pi name v r binderType bodyFn = DSL $ \p i ->
    let varType = unDSL binderType p i
        var = boundVar i
        form = approxPiForm name v
        binder = Binder form v r varType
        body = unDSL (bodyFn var) p (i + 1)
     in Pi p binder body

  lam name v r binderType bodyFn = DSL $ \p i ->
    let varType = unDSL binderType p i
        var = boundVar i
        binder = Binder (BinderDisplayForm (OnlyName name mempty) True) v r varType
        body = unDSL (bodyFn var) p (i + 1)
     in Lam p binder body

  app fun args = DSL $ \p i ->
    let fun' = unDSL fun p i
        args' = fmap (\(v, r, e) -> Arg v r (unDSL e p i)) args
     in App fun' args'

  recordProj recordType r field = DSL $ \p i -> do
    let recordType' = unDSL recordType p i
    let r' = unDSL r p i
    RecordProj p recordType' r' field

  record recordType fields = DSL $ \p i -> do
    let fields' = fmap (\(fieldName, fieldExpr) -> (fieldName, unDSL fieldExpr p i)) fields
    let recordType' = unDSL recordType p i
    Record p recordType' fields'

--------------------------------------------------------------------------------
-- AST
--------------------------------------------------------------------------------

-- | Explicit function type
infixr 4 ~>

(~>) :: DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin
x ~> y = pi Nothing Explicit Relevant x (const y)

-- | Irrelevant explicit function type
infixr 4 .~>

(.~>) :: DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin
x .~> y = pi Nothing Explicit Irrelevant x (const y)

-- | Implicit function type
infixr 4 ~~>

(~~>) :: DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin
x ~~> y = pi Nothing (Implicit False) Relevant x (const y)

-- | Instance function type
infixr 4 ~~~>

(~~~>) :: DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin
x ~~~> y = pi Nothing (Instance False) Relevant x (const y)

-- | Irrelevant instance function type
infixr 4 .~~~>

(.~~~>) :: DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin
x .~~~> y = pi Nothing (Instance False) Irrelevant x (const y)

explLam :: Name -> DSLExpr builtin -> (DSLExpr builtin -> DSLExpr builtin) -> DSLExpr builtin
explLam n = lam n Explicit Relevant

implLam :: Name -> DSLExpr builtin -> (DSLExpr builtin -> DSLExpr builtin) -> DSLExpr builtin
implLam n = lam n (Implicit False) Relevant

instLam :: Name -> DSLExpr builtin -> (DSLExpr builtin -> DSLExpr builtin) -> DSLExpr builtin
instLam n = lam n (Instance False) Relevant

implTypeDoubleLam :: (DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin) -> DSLExpr builtin
implTypeDoubleLam f =
  implLam "t1" type0 $ \t1 ->
    implLam "t2" type0 $ \t2 ->
      f t1 t2

implTypeTripleLam :: (DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin) -> DSLExpr builtin
implTypeTripleLam f =
  implLam "t1" type0 $ \t1 ->
    implLam "t2" type0 $ \t2 ->
      implLam "t3" type0 $ \t3 ->
        f t1 t2 t3

infixl 6 @@

(@@) :: DSLExpr builtin -> NonEmpty (DSLExpr builtin) -> DSLExpr builtin
(@@) f args = app f (fmap (Explicit,Relevant,) args)

infixl 6 .@@

(.@@) :: DSLExpr builtin -> NonEmpty (DSLExpr builtin) -> DSLExpr builtin
(.@@) f args = app f (fmap (Explicit,Irrelevant,) args)

infixl 6 @@@

(@@@) :: DSLExpr builtin -> NonEmpty (DSLExpr builtin) -> DSLExpr builtin
(@@@) f args = app f (fmap (Implicit True,Relevant,) args)

infixl 6 .@@@

(.@@@) :: DSLExpr builtin -> NonEmpty (DSLExpr builtin) -> DSLExpr builtin
(.@@@) f args = app f (fmap (Implicit True,Irrelevant,) args)

infixl 6 @@@@

(@@@@) :: DSLExpr builtin -> NonEmpty (DSLExpr builtin) -> DSLExpr builtin
(@@@@) f args = app f (fmap (Instance True,Relevant,) args)

infixl 6 .@@@@

(.@@@@) :: DSLExpr builtin -> NonEmpty (DSLExpr builtin) -> DSLExpr builtin
(.@@@@) f args = app f (fmap (Instance True,Irrelevant,) args)

naryFunc :: Int -> DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin
naryFunc n a b = foldr (\_ r -> a ~> r) b ([0 .. n - 1] :: [Int])

forAllExpl :: Name -> DSLExpr builtin -> (DSLExpr builtin -> DSLExpr builtin) -> DSLExpr builtin
forAllExpl name = pi (Just name) Explicit Relevant

forAll :: Name -> DSLExpr builtin -> (DSLExpr builtin -> DSLExpr builtin) -> DSLExpr builtin
forAll name = pi (Just name) (Implicit False) Relevant

forAllIrrelevant :: Name -> DSLExpr builtin -> (DSLExpr builtin -> DSLExpr builtin) -> DSLExpr builtin
forAllIrrelevant name = pi (Just name) (Implicit False) Irrelevant

forAllInstance :: Name -> DSLExpr builtin -> (DSLExpr builtin -> DSLExpr builtin) -> DSLExpr builtin
forAllInstance name = pi (Just name) (Instance False) Relevant

universe :: UniverseLevel -> DSLExpr builtin
universe u = DSL $ \p _ -> Universe p u

type0 :: DSLExpr builtin
type0 = universe $ UniverseLevel 0

forAllTypes :: (DSLExpr builtin -> DSLExpr builtin) -> DSLExpr builtin
forAllTypes f =
  forAll "t" type0 $ \t ->
    f t

forAllTypePairs :: (DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin) -> DSLExpr builtin
forAllTypePairs f =
  forAll "t1" type0 $ \t1 ->
    forAll "t2" type0 $ \t2 ->
      f t1 t2

forAllTypeTriples :: (DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin) -> DSLExpr builtin
forAllTypeTriples f =
  forAll "t1" type0 $ \t1 ->
    forAll "t2" type0 $ \t2 ->
      forAll "t3" type0 $ \t3 ->
        f t1 t2 t3

builtin :: builtin -> DSLExpr builtin
builtin b = DSL $ \p _ -> Builtin p b
