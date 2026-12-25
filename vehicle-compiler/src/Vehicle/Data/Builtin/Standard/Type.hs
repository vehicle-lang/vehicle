{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Standard.Type () where

import Data.Map (Map)
import Data.Map qualified as Map
import Data.Proxy (Proxy (..))
import Vehicle.Compile.Prelude
import Vehicle.Compile.Scope.Core
import Vehicle.Compile.Sugar.Core
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.Monad.Class
import Vehicle.Data.AST.Expr.Desugared qualified as D (Expr (..), normAppList)
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Interface.Type
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Data.Builtin.Standard.Normalise ()
import Vehicle.Data.Code.DSL
import Vehicle.Data.DSL
import Vehicle.Data.Tensor
import Prelude hiding (pi)

--------------------------------------------------------------------------------
-- Scoping
--------------------------------------------------------------------------------

instance DesugarableBuiltin Builtin where
  elabUnitLiteral p = D.Builtin p $ BuiltinConstructor UnitLiteral
  elabBoolLiteral p = D.Builtin p . BuiltinConstructor . BoolTensorLiteral . ZeroDimTensor
  elabNatLiteral p n = do
    let fromNat = D.Builtin p (TypeClassOp FromNatTC)
    D.normAppList fromNat $ fmap explicit [D.Builtin p $ BuiltinConstructor $ NatLiteral n]
  elabDecimalLiteral p r = do
    let fromRat = D.Builtin p (TypeClassOp FromRatTC)
    D.normAppList fromRat $ fmap explicit [D.Builtin p $ BuiltinConstructor $ RatTensorLiteral $ ZeroDimTensor r]

-- | References to the stdlib declarations that define the derived builtins
-- are scoped as the builtins themselves, so that later passes (e.g. the ITP
-- backends) can recognise them. The names of enums and tensor records are
-- shorthand for the types of tensors of rank zero of them.
instance ScopableBuiltin Builtin where
  scopedReferenceTo p = \case
    DefEnum (DefEnumInfo _ ident constructors) -> Just $ rankZeroTensorOf $ EnumType $ Enumeration ident (fmap snd constructors)
    DefRecord info@(DefRecordInfo _ ident _ _ _ _) | isTensorRecord info -> Just $ rankZeroTensorOf $ TensorRecordType ident
    decl -> Builtin (provenanceOf decl) <$> Map.lookup (identifierOf decl) derivedFunctionsByIdentifier
    where
      rankZeroTensorOf elementType = fromDSL p $ tTensor (builtinType elementType) dimNil

derivedFunctionsByIdentifier :: Map Identifier Builtin
derivedFunctionsByIdentifier =
  Map.fromList [(identifierOf f, DerivedFunction f) | f <- enumerate]

--------------------------------------------------------------------------------
-- Typing
--------------------------------------------------------------------------------

-- See https://github.com/joelberkeley/spidr/blob/master/spidr/src/Tensor.idr for a dependent tensor type-system

instance TypableBuiltin Builtin where
  typeBuiltin = typeStandardBuiltin
  useDependentMetas _ = True
  isConstructor = isStandardConstructor
  isCastConstraint e = case e of
    Right (TypeClass c) -> c `elem` ([IsTensorType, HasNatLits, HasRatLits, HasVecLits] :: [TypeClass])
    _ -> False

-- | Return the type of the provided builtin.
isStandardConstructor :: Builtin -> Bool
isStandardConstructor = \case
  BuiltinConstructor {} -> True
  BuiltinFunction {} -> False
  BuiltinCast {} -> False
  TypeClassOp {} -> False
  TypeClass {} -> True
  BuiltinType {} -> True
  NatInDomainConstraint {} -> True
  DerivedFunction {} -> False

-- | Return the type of the provided builtin.
typeStandardBuiltin :: (MonadTypeChecker Builtin m) => Provenance -> Builtin -> m (CheckingType Builtin)
typeStandardBuiltin p = \case
  DerivedFunction f -> getDeclType (Proxy @Builtin) (identifierOf f)
  BuiltinType s -> return $ fromDSL p $ typeOfBuiltinType s
  BuiltinConstructor c -> return $ fromDSL p $ typeOfBuiltinConstructor c
  BuiltinFunction f -> return $ fromDSL p $ typeOfBuiltinFunction f
  BuiltinCast c -> return $ fromDSL p $ typeOfBuiltinCast c
  TypeClassOp tcOp -> return $ fromDSL p $ typeOfTypeClassOp tcOp
  TypeClass tc -> return $ fromDSL p $ typeOfTypeClass tc
  NatInDomainConstraint {} -> return $ fromDSL p typeOfNatInDomainConstraint

typeOfTypeClass :: TypeClass -> DSLExpr Builtin
typeOfTypeClass tc = case tc of
  HasNatLits {} -> type0 ~> type0
  HasRatLits -> type0 ~> type0
  HasVecLits {} -> type0 ~> type0 ~> tNat ~> type0
  IsTensorType {} -> typeOfBuiltinType TensorType

typeOfTypeClassOp :: TypeClassOp -> DSLExpr Builtin
typeOfTypeClassOp b = case b of
  TensorTypeTC ->
    forAllExpl "t" type0 $ \t ->
      pi (Just "ds") Explicit Irrelevant tDims $ \ds ->
        isTensorType t ds ~~~> type0
  FromNatTC -> forAllTypes $ \t -> hasNatLits t ~~~> typeOfFromNat t
  FromRatTC -> forAllTypes $ \t -> hasRatLits t ~~~> typeOfFromRat t
  VecLiteralTC -> typeOfVectorLiteral

typeOfBuiltinCast :: BuiltinCast -> DSLExpr Builtin
typeOfBuiltinCast = \case
  FromNat dom -> case dom of
    FromNatToNat -> typeOfFromNat tNat
    FromNatToIndex -> forAllIrrelevantNat "n" $ \s -> typeOfFromNat (tIndexTensor s dimNil)
    FromNatToRat -> typeOfFromNat (tRatTensor dimNil)
  FromRat dom -> case dom of
    FromRatToRat -> typeOfFromRat (tRatTensor dimNil)
  FromVectorToList -> typeOfFromVectorToList

typeOfFromVectorToList :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfFromVectorToList =
  forAllTypes $ \t ->
    forAllDim Relevant $ \d ->
      typeOfVecLiteralCast (tList t) t d

typeOfNatInDomainConstraint :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfNatInDomainConstraint = forAll "A" type0 $ \t -> tNat ~> t ~> type0

natInDomainConstraint :: DSLExpr Builtin -> DSLExpr Builtin -> DSLExpr Builtin
natInDomainConstraint n t = builtin NatInDomainConstraint @@ [n, t]

typeOfFromNat :: DSLExpr Builtin -> DSLExpr Builtin
typeOfFromNat t = forAllExpl "n" tNat $ \n -> natInDomainConstraint n t .~~~> t

typeOfFromRat :: DSLExpr Builtin -> DSLExpr Builtin
typeOfFromRat t = tRatTensor dimNil ~> t

typeOfVectorLiteral :: DSLExpr Builtin
typeOfVectorLiteral =
  forAll "tCont" type0 $ \tCont ->
    forAll "tElem" type0 $ \tElem ->
      forAllDim Relevant $ \d ->
        hasVecLits tCont tElem d
          ~~~> typeOfVecLiteralCast tCont tElem d
