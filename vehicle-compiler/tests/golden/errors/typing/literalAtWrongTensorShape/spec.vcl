-- Tests the error when a scalar literal is used where a tensor is expected (see #976).

network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = f 0 ! 0 > 0
