-- Tests that a network's type may depend on an inferable parameter whose value
-- can only be inferred from a dataset declared after it, as the file of the
-- network does not contain the sizes.
parameter n:
  type = Nat
  inferable = True

network f:
  input x:
    type = Tensor Real [n]
  output y:
    type = Tensor Real [n]

dataset d:
  type = Vector Nat n
