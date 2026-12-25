parameter n:
  type = Nat

network f:
  input x:
    type = Tensor Real [n]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = f (foreach i . 0) ! 0 >= 0
