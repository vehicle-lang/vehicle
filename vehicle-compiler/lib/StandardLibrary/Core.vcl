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
-- Arithmetic type classes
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
-- Comparison type classes
--------------------------------------------------------------------------------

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
