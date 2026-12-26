-- Tests that a parameter can be inferred from a dataset even though the dataset
-- itself cannot be checked, as the network that determines 'm' is not provided.
parameter n:
  type = Nat
  inferable = True

parameter m:
  type = Nat
  inferable = True

dataset d:
  type = Vector (Index m) n

network f:
  input x:
    type = Tensor Real [3]
  output y:
    type = Tensor Real [m]
