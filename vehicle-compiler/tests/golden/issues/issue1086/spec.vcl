network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Real

property p:
  type = Bool
  definition = forall x . (0 <= x ! 0 <= 1) => f x >= 0
