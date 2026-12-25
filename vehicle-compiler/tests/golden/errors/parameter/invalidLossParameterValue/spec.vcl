network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = forall x . -1 <= x ! 0 <= 1 => f x ! 0 >= 0
