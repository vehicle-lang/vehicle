import StandardLibrary.Core

--------------------------------------------------------------------------------
-- Finite types
--------------------------------------------------------------------------------

-- A type `t` is finite if it is in bijection with `Index n` for some `n`.
-- Operations over finite types are defined by translating them into the
-- corresponding operations over `Index n`.
typeclass record IsFinite (t : Type) (n : Nat):
  toIndex : t -> Index n
  fromIndex : Index n -> t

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

--------------------------------------------------------------------------------
-- Quantifiers
--------------------------------------------------------------------------------

-- Quantifiers over the tensors of a finite type `t`, i.e. a type of which the
-- tensors of rank zero are finite. The conversion from the indices is
-- eta-expanded, as type-class operations must be applied.
forallFinite : {t : Type} -> {n : Nat} -> {ds : List Nat} -> {{IsFinite (NonCastingTensor t []) n}} -> (NonCastingTensor t ds -> Bool) -> Bool
forallFinite f = quantifyForallFiniteTensor (\i -> fromIndex i) f

existsFinite : {t : Type} -> {n : Nat} -> {ds : List Nat} -> {{IsFinite (NonCastingTensor t []) n}} -> (NonCastingTensor t ds -> Bool) -> Bool
existsFinite f = quantifyExistsFiniteTensor (\i -> fromIndex i) f

-- Quantifiers
typeclass record HasQuantifier t:
  forallTC : (t -> Bool) -> Bool
  existsTC : (t -> Bool) -> Bool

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

--------------------------------------------------------------------------------
-- Quantifiers over lists
--------------------------------------------------------------------------------

forallInList : (a -> Bool) -> List a -> Bool
forallInList f xs = fold (\x y -> x and y) True (map f xs)

existsInList : (a -> Bool) -> List a -> Bool
existsInList f xs = fold (\x y -> x or y) False (map f xs)

--------------------------------------------------------------------------------
-- Foreach over lists
--------------------------------------------------------------------------------

foreachInList : (a -> b) -> List a -> List b
foreachInList f xs = map f xs
