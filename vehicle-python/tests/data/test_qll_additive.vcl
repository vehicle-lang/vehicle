network f:
  input x:
    type = Real
  output y:
    type = Real

property property:
  type = Bool
  definition = forall x . 0 < x < 1 => 0 < f x < 1
