network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = forall x . (x ! 0) * (x ! 0) > 0 and f x ! 0 > 0
