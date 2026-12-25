unused : Bool
unused = forall (x : Real) . True

network f:
  input x:
    type = Real
  output y:
    type = Real

property expandedExpr:
  type = Bool
  definition = forall x . 0 < x < 1 => x >= f x

property parallel:
  type = Bool
  definition = (forall x . 0 < x < 1 => f x >= 0) and (exists y . 0 < y < 1 and f y >= 5)
