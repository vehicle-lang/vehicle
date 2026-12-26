network f:
  input x:
    type = Real
  output y:
    type = Real

property p:
  type = Bool
  definition = if (forall x . 0 < x < 1 => f x > 0) then True else False
