-- The value inferred from the network contradicts that inferred from the dataset.
parameter n:
  type = Nat
  inferable = True

dataset d:
  type = Vector Nat n

network f:
  input x:
    type = Tensor Real [n]
  output y:
    type = Tensor Real [1]
