network f:
  input x:
    type = Real
  output y:
    type = Real

property existBelowAnd:
  type = Bool
  definition = (exists x1 . 0 < x1 < 1 and f x1 >= 1) and (exists x2 . 1 < x2 < 2 and f x2 >= 2)

property forallBelowAnd:
  type = Bool
  definition = (forall x1 . 0 < x1 < 1 => f x1 >= 1) and (forall x2 . 1 < x2 < 2 => f x2 >= 2)

property existsAndForallDifferentScopes:
  type = Bool
  definition = (exists (x1 : Real) . 0 < x1 < 1 and f x1 >= 1) and (forall (x2 : Real) . 1 < x2 < 2 => f x2 >= 2)
