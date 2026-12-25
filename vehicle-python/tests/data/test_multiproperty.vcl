network f:
  input x:
    type = Real
  output y:
    type = Real

property p:
  type = Vector Bool 2
  definition = [exists x . 0 < x < 1 and (f x >= 0 or f x <= 1), forall x . 0 < x < 1 => f x <= 1]
