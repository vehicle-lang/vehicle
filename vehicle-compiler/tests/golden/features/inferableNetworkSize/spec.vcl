-- Tests that the sizes of a network's tensors may depend on an inferable
-- parameter whose value is inferred from a dataset declared before it.
parameter n:
  type = Nat
  inferable = True

dataset d:
  type = Vector Nat n

network f:
  input x:
    type = Tensor Real [n]
  output y:
    type = Tensor Real [n]
