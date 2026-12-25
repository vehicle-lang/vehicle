-- The file of the network does not contain any shapes.
parameter n:
  type = Nat
  inferable = True

network f:
  input x:
    type = Tensor Real [n]
  output y:
    type = Tensor Real [1]
