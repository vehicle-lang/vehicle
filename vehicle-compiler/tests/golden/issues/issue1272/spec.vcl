network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Real

-- `x ! 0 >= x ! 1` should not be converted to a bound
property p:
  type = Bool
  definition = forall x . (x ! 0 >= x ! 1) => f x >= 0.5

-- `(forall i . x ! 0 <= x ! i)` should not be converted to a bound
property q:
  type = Bool
  definition = forall x . (forall i . x ! 0 <= x ! i) => f x >= 0.5

-- `x ! i <= y ! 0` should not be converted to a bound
property r:
  type = Bool
  definition = forall x y . (forall i . x ! i <= y ! 0) => f x >= f y
