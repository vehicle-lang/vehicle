-- Tests that the types of resources may depend on inferable parameters whose
-- values are only inferred from resources that are declared later on.
parameter n:
  type = Nat
  inferable = True

parameter outputSize:
  type = Nat
  inferable = True

-- Can only be checked once 'labels' has been read.
parameter chosen:
  type = Index n

-- Can only be read once 'f' has been read.
dataset labels:
  type = Vector (Index outputSize) n

network f:
  input x:
    type = Tensor Real [3]
  output y:
    type = Tensor Real [outputSize]

property p:
  type = Bool
  definition = forall x . (forall j . 0 <= x ! j <= 1) => f x ! (labels ! chosen) > 0
