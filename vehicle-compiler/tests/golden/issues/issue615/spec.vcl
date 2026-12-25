network f:
  input x:
    type = Real
  output y:
    type = Real

property p:
  type = Bool
  definition = forall (x : Real) . 0 < x < 1 =>
    (if f x > 0.5 then 1 else 0) == 0
