network f:
  input x:
    type = Real
  output y:
    type = Real

property increasing:
  type = Bool
  definition = forall x . 0 < x < 1 => x <= f x
