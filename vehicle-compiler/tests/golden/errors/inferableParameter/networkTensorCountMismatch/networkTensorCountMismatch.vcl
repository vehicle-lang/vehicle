-- The network has two inputs.
parameter n:
  type = Nat
  inferable = True

network f:
  input x:
    type = Tensor Real [n]
  output y:
    type = Tensor Real [1]
