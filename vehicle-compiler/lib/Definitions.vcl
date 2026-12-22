--------------------------------------------------------------------------------
-- Type annotations
--------------------------------------------------------------------------------

-- Implementation of the `:` syntax
typeAnn : (t : Type) -> t -> t
typeAnn t a = a

--------------------------------------------------------------------------------
-- Container type classes
--------------------------------------------------------------------------------

-- HasAt
@typeclass
record HasAt t1 t2 t3 where
  { atTC : t1 -> t2 -> t3
  }

@instance
vectorHasAt : HasAt (Vector t d) (Index d) t
vectorHasAt = { atTC = atVector }

@instance
tensorHasAt : HasAt (NonCastingTensor t (d :: ds)) (Index d) (NonCastingTensor t ds)
tensorHasAt = { atTC = atTensor }

-- HasForeach
@typeclass
record HasForeach t1 t2 t3 where
  { foreachTC : (t2 -> t3) -> t1
  }

@instance
vectorHasForeach : HasForeach (Vector t d) (Index d) t
vectorHasForeach = { foreachTC = foreachVector }

@instance
tensorHasForeach : HasForeach (NonCastingTensor t (d :: ds)) (Index d) (NonCastingTensor t ds)
tensorHasForeach = { foreachTC = foreachTensor }

-- HasMap
@typeclass
record HasMap (f : Type -> Type) where
  { mapTC : (a -> b) -> f a -> f b
  }

@instance
listHasMap : HasMap List
listHasMap = { mapTC = mapList }

-- HasFold
@typeclass
record HasFold (f : Type -> Type) where
  { foldTC : (a -> b -> b) -> b -> f a -> b
  }

@instance
listHasFold : HasFold List
listHasFold = { foldTC = foldList }

--------------------------------------------------------------------------------
-- Bool
--------------------------------------------------------------------------------

forallInList : (a -> Bool) -> List a -> Bool
forallInList f xs = fold (\x y -> x and y) True (map f xs)

existsInList : (a -> Bool) -> List a -> Bool
existsInList f xs = fold (\x y -> x or y) False (map f xs)

--------------------------------------------------------------------------------
-- Type classes
--------------------------------------------------------------------------------

-- HasAdd
@typeclass
record HasAdd t1 t2 t3 where
  { addTC : t1 -> t2 -> t3
  }

@instance(default=0)
natHasAdd : HasAdd Nat Nat Nat
natHasAdd = { addTC = addNat }

@instance(default=1)
realTensorHasAdd : HasAdd (Tensor Real dims) (Tensor Real dims) (Tensor Real dims)
realTensorHasAdd = { addTC = addRealTensor }

-- HasSub
@typeclass
record HasSub t1 t2 t3 where
  { subTC : t1 -> t2 -> t3
  }

@instance
realTensorHasSub : HasSub (Tensor Real dims) (Tensor Real dims) (Tensor Real dims)
realTensorHasSub = { subTC = subRealTensor }

-- HasMul
@typeclass
record HasMul t1 t2 t3 where
  { mulTC : t1 -> t2 -> t3
  }

@instance(default=0)
natHasMul : HasMul Nat Nat Nat
natHasMul = { mulTC = mulNat }

@instance(default=1)
realTensorHasMul : HasMul (Tensor Real dims) (Tensor Real dims) (Tensor Real dims)
realTensorHasMul = { mulTC = mulRealTensor }

-- HasDiv
@typeclass
record HasDiv t1 t2 t3 where
  { divTC : t1 -> t2 -> t3
  }

@instance
realTensorHasDiv : HasDiv (Tensor Real dims) (Tensor Real dims) (Tensor Real dims)
realTensorHasDiv = { divTC = divRealTensor }

-- HasNeg
@typeclass
record HasNeg t1 t2 where
  { negTC : t1 -> t2
  }

@instance
realTensorHasNeg : HasNeg (Tensor Real dims) (Tensor Real dims)
realTensorHasNeg = { negTC = negRealTensor }

--------------------------------------------------------------------------------
-- Finite types
--------------------------------------------------------------------------------

-- A type `t` is finite if it is in bijection with `Index n` for some `n`.
-- Operations over finite types are defined by translating them into the
-- corresponding operations over `Index n`.
@typeclass
record IsFinite (t : Type) (n : Nat) where
  { toIndex : t -> Index n
  , fromIndex : Index n -> t
  }

@instance
indexIsFinite : IsFinite (Index n) n
indexIsFinite =
  { toIndex = \i -> i
  , fromIndex = \i -> i
  }

@instance
boolIsFinite : IsFinite Bool 2
boolIsFinite =
  { toIndex = \b -> if b then 1 else 0
  , fromIndex = \i -> compareIndexEq i 1
  }

-- Quantifiers over the tensors of a finite type `t`, i.e. a type of which the
-- tensors of rank zero are finite. The conversion from the indices is
-- eta-expanded, as type-class operations must be applied.
forallFinite : {t : Type} -> {n : Nat} -> {ds : List Nat} -> {{IsFinite (NonCastingTensor t []) n}} -> (NonCastingTensor t ds -> Bool) -> Bool
forallFinite f = quantifyForallFiniteTensor (\i -> fromIndex i) f

existsFinite : {t : Type} -> {n : Nat} -> {ds : List Nat} -> {{IsFinite (NonCastingTensor t []) n}} -> (NonCastingTensor t ds -> Bool) -> Bool
existsFinite f = quantifyExistsFiniteTensor (\i -> fromIndex i) f

-- Quantifiers
@typeclass
record HasQuantifier t where
  { forallTC : (t -> Bool) -> Bool
  , existsTC : (t -> Bool) -> Bool
  }

@instance
indexTensorHasQuantifier : HasQuantifier (NonCastingTensor (NonCastingIndex n) ds)
indexTensorHasQuantifier =
  { forallTC = forallFinite
  , existsTC = existsFinite
  }

@instance
boolTensorHasQuantifier : HasQuantifier (Tensor Bool ds)
boolTensorHasQuantifier =
  { forallTC = forallFinite
  , existsTC = existsFinite
  }

@instance
tensorHasQuantifier : HasQuantifier (Tensor Real ds)
tensorHasQuantifier =
  { forallTC = quantifyForallRealTensor
  , existsTC = quantifyExistsRealTensor
  }

-- Property types
@typeclass
record HasValidPropertyType (t : Type) where {}

@instance
boolTensorHasValidPropertyType : HasValidPropertyType (Tensor Bool dims)
boolTensorHasValidPropertyType = {}

@instance
vectorHasValidPropertyType : {{HasValidPropertyType t}} -> HasValidPropertyType (Vector t dim)
vectorHasValidPropertyType = {}

-- Parameter types
@typeclass
record HasValidInferableParameterType (t : Type) where {}

@instance
natHasValidInferableParameterType : HasValidInferableParameterType Nat
natHasValidInferableParameterType = {}

@typeclass
record HasValidNonInferableParameterType (t : Type) where {}

@instance
boolHasValidNonInferableParameterType : HasValidNonInferableParameterType Bool
boolHasValidNonInferableParameterType = {}

@instance
indexHasValidNonInferableParameterType : HasValidNonInferableParameterType (Index n)
indexHasValidNonInferableParameterType = {}

@instance
natHasValidNonInferableParameterType : HasValidNonInferableParameterType Nat
natHasValidNonInferableParameterType = {}

@instance
realHasValidNonInferableParameterType : HasValidNonInferableParameterType Real
realHasValidNonInferableParameterType = {}

-- Tensor-like record types
@typeclass
record HasValidTensorLikeType (t : Type) where {}

@instance
tensorHasValidTensorLikeType : HasValidTensorLikeType (NonCastingTensor t dims)
tensorHasValidTensorLikeType = {}

-- Network IO
@typeclass
record HasValidNetworkIOType (t : Type) where {}

@instance
realTensorHasValidNetworkIOType : HasValidNetworkIOType (Tensor Real dims)
realTensorHasValidNetworkIOType = {}

-- Network Fields
@typeclass
record HasValidNetworkFieldType (t : Type) where {}

@instance
realTensorHasValidNetworkFieldType : HasValidNetworkFieldType (Tensor Real dims)
realTensorHasValidNetworkFieldType = {}

-- Network types
@typeclass
record HasValidNetworkType (t : Type) where {}

@instance
tensorToTensorHasValidNetworkType : {{ HasValidNetworkIOType t1 }} -> {{ HasValidNetworkIOType t2 }} -> HasValidNetworkType ( t1 -> t2 )
tensorToTensorHasValidNetworkType = {}

-- Comparisons
@typeclass
record HasEq t1 t2 where
  { eqTC : t1 -> t2 -> Bool
  , neTC : t1 -> t2 -> Bool
  }

@typeclass
record HasOrder t1 t2 where
  { leTC : t1 -> t2 -> Bool
  , ltTC : t1 -> t2 -> Bool
  , geTC : t1 -> t2 -> Bool
  , gtTC : t1 -> t2 -> Bool
  }

@instance
indexHasEq : HasEq (Index n1) (Index n2)
indexHasEq =
  { eqTC = compareIndexEq
  , neTC = compareIndexNe
  }

@instance
indexHasOrder : HasOrder (Index n1) (Index n2)
indexHasOrder =
  { leTC = compareIndexLe
  , ltTC = compareIndexLt
  , geTC = compareIndexGe
  , gtTC = compareIndexGt
  }

@instance
natHasEq : HasEq Nat Nat
natHasEq =
  { eqTC = compareNatEq
  , neTC = compareNatNe
  }

@instance
natHasOrder : HasOrder Nat Nat
natHasOrder =
  { leTC = compareNatLe
  , ltTC = compareNatLt
  , geTC = compareNatGe
  , gtTC = compareNatGt
  }

@instance
realTensorEmptyDimsHasEq : HasEq (Tensor Real []) (Tensor Real [])
realTensorEmptyDimsHasEq =
  { eqTC = compareRatTensorPointwiseEq
  , neTC = compareRatTensorPointwiseNe
  }

@instance
realTensorEmptyDimsHasOrder : HasOrder (Tensor Real []) (Tensor Real [])
realTensorEmptyDimsHasOrder =
  { leTC = compareRatTensorPointwiseLe
  , ltTC = compareRatTensorPointwiseLt
  , geTC = compareRatTensorPointwiseGe
  , gtTC = compareRatTensorPointwiseGt
  }

@instance
realTensorHasEq : HasEq (Tensor Real (dim :: dims)) (Tensor Real (dim :: dims))
realTensorHasEq =
  { eqTC = compareRatTensorReducedEq
  , neTC = compareRatTensorReducedNe
  }

@instance
realTensorHasOrder : HasOrder (Tensor Real (dim :: dims)) (Tensor Real (dim :: dims))
realTensorHasOrder =
  { leTC = compareRatTensorReducedLe
  , ltTC = compareRatTensorReducedLt
  , geTC = compareRatTensorReducedGe
  , gtTC = compareRatTensorReducedGt
  }

-- Dataset tensor element types
@typeclass
record HasValidDatasetTensorElementType (t : Type) where {}

@instance
natHasValidDatasetTensorElementType : HasValidDatasetTensorElementType Nat
natHasValidDatasetTensorElementType = {}

@instance(default=0)
realHasValidDatasetTensorElementType : HasValidDatasetTensorElementType NonCastingReal
realHasValidDatasetTensorElementType = {}

@instance
indexHasValidDatasetTensorElementType : HasValidDatasetTensorElementType (NonCastingIndex n)
indexHasValidDatasetTensorElementType = {}

-- Dataset list element types
@typeclass
record HasValidDatasetListElementType (t : Type) where {}

@instance
listHasValidDatasetListElementType : {{HasValidDatasetListElementType t}} -> HasValidDatasetListElementType (List t)
listHasValidDatasetListElementType = {}

@instance
vectorHasValidDatasetListElementType : {{HasValidDatasetListElementType t}} -> HasValidDatasetListElementType (Vector t dim)
vectorHasValidDatasetListElementType = {}

@instance
tensorHasValidDatasetListElementType : {{HasValidDatasetTensorElementType t}} -> HasValidDatasetListElementType (NonCastingTensor t dims)
tensorHasValidDatasetListElementType = {}

@instance
natHasValidDatasetListElementType : HasValidDatasetListElementType Nat
natHasValidDatasetListElementType = {}

-- Dataset types
@typeclass
record HasValidDatasetType (t : Type) where {}

@instance
listHasValidDatasetType : {{HasValidDatasetListElementType t}} -> HasValidDatasetType (List t)
listHasValidDatasetType = {}

@instance
vectorHasValidDatasetType : {{HasValidDatasetListElementType t}} -> HasValidDatasetType (Vector t dim)
vectorHasValidDatasetType = {}

@instance
tensorHasValidDatasetType : {{HasValidDatasetTensorElementType t}} -> HasValidDatasetType (NonCastingTensor t dims)
tensorHasValidDatasetType = {}

--------------------------------------------------------------------------------
-- Loss logics
--------------------------------------------------------------------------------

{-
record DifferentiableElementLogic where
  { true             : Real
  , false            : Real
  , negation         : Real -> Real
  , conjunction      : Real -> Real -> Real
  , disjunction      : Real -> Real -> Real
  , lessThan         : Real -> Real -> Real
  , lessEqualThan    : Real -> Real -> Real
  , greaterThan      : Real -> Real -> Real
  , greaterEqualThan : Real -> Real -> Real
  , equal            : Real -> Real -> Real
  , notEqual         : Real -> Real -> Real
  }
-}

record DifferentiableTensorLogic where
  { trueElement               : Real
  , falseElement              : Real
  , pointwiseNegation         : Tensor Real dims -> Tensor Real dims
  , pointwiseConjunction      : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , pointwiseDisjunction      : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , pointwiseLessThan         : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , pointwiseLessEqualThan    : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , pointwiseGreaterThan      : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , pointwiseGreaterEqualThan : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , pointwiseEqual            : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , pointwiseNotEqual         : Tensor Real dims -> Tensor Real dims -> Tensor Real dims
  , reduceConjunction         : Tensor Real dims -> Real
  , reduceDisjunction         : Tensor Real dims -> Real
  }

VehicleLoss : DifferentiableTensorLogic
VehicleLoss =
  { trueElement                = -infinity
  , falseElement               = infinity
  , pointwiseNegation          = \x -> -x
  , pointwiseConjunction       = \x y -> max x y
  , pointwiseDisjunction       = \x y -> min x y
  , pointwiseLessThan          = \x y -> x - y
  , pointwiseLessEqualThan     = \x y -> x - y
  , pointwiseGreaterThan       = \x y -> y - x
  , pointwiseGreaterEqualThan  = \x y -> y - x
  , pointwiseEqual             = \x y -> min (x - y) (y - x)
  , pointwiseNotEqual          = \x y -> max (x - y) (y - x)
  , reduceConjunction          = \xs -> reduceMax xs
  , reduceDisjunction          = \xs -> reduceMin xs
  }

DL2Loss : DifferentiableTensorLogic
DL2Loss =
  { trueElement                = 0
  , falseElement               = infinity
  , pointwiseNegation          = \{dims} x -> (const 1 dims) / x
  , pointwiseConjunction       = \x y -> x + y
  , pointwiseDisjunction       = \x y -> x * y
  , pointwiseLessThan          = \{dims} x y -> max (const 0 dims) (x - y)
  , pointwiseLessEqualThan     = \{dims} x y -> max (const 0 dims) (x - y)
  , pointwiseGreaterThan       = \{dims} x y -> max (const 0 dims) (y - x)
  , pointwiseGreaterEqualThan  = \{dims} x y -> max (const 0 dims) (y - x)
  , pointwiseEqual             = \x y -> max (x - y) (y - x)
  , pointwiseNotEqual          = \{dims} x y -> (const 1 dims) / max (x - y) (y - x)
  , reduceConjunction          = \xs -> reduceAdd xs
  , reduceDisjunction          = \xs -> reduceMul xs
  }

-- | The temperature of the `QLLAdditive` logic. The larger its value, the more
-- closely the logic's conjunction and disjunction approximate `max` and `min`.
@parameter
qllTemperature : Real

QLLAdditive : DifferentiableTensorLogic
QLLAdditive =
  { trueElement                = -infinity
  , falseElement               = infinity
  , pointwiseNegation          = \x -> -x
  , pointwiseConjunction       = \{dims} x y -> (const (1 / qllTemperature) dims) * log (exp (const qllTemperature dims * x) + exp (const qllTemperature dims * y))
  , pointwiseDisjunction       = \{dims} x y -> -(const (1 / qllTemperature) dims) * log (exp (const (-qllTemperature) dims * x) + exp (const (-qllTemperature) dims * y))
  , pointwiseLessThan          = \x y -> x - y
  , pointwiseLessEqualThan     = \x y -> x - y
  , pointwiseGreaterThan       = \x y -> y - x
  , pointwiseGreaterEqualThan  = \x y -> y - x
  , pointwiseEqual             = \x y -> max (x - y) (y - x)
  , pointwiseNotEqual          = \x y -> - max (x - y) (y - x)
  , reduceConjunction          = \{dims} xs -> (1 / qllTemperature) * log (reduceAdd (exp (const qllTemperature dims * xs)))
  , reduceDisjunction          = \{dims} xs -> -(1 / qllTemperature) * log (reduceAdd (exp (const (-qllTemperature) dims * xs)))
  }

--------------------------------------------------------------------------------
-- Encodings
--------------------------------------------------------------------------------

-- Encodings of the elements of a finite type `t` as tensors of reals, for
-- example to give the inputs of a network that are not reals, via the `encode`
-- option of the `@network` annotation.

-- The one-hot encoding, i.e. the vector that is `1` at the index of the
-- element and `0` everywhere else.
oneHot : {t : Type} -> {n : Nat} -> {{IsFinite t n}} -> t -> Tensor Real [n]
oneHot x = foreach i . if i == toIndex x then 1 else 0

-- The ordinal encoding, i.e. the index of the element as a real. It is
-- calculated by counting the indices that are smaller than the element's, as
-- there is no conversion from indices to reals.
ordinal : {t : Type} -> {n : Nat} -> {{IsFinite t n}} -> t -> Real
ordinal {t} {n} x = reduceAdd (typeAnn (Tensor Real [n]) (foreach i . if i < toIndex x then 1 else 0))
