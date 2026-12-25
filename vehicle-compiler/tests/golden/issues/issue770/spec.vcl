parameter n:
  type = Nat

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [n + 1]

property p:
  type = Bool
  definition = f [0] ! 0 >= 0
