network f:
  input x:
    type = Real
  output y:
    type = Real

property p:
  type = Bool
  definition = (forall x . f x > 0) or True

property multiProperty:
  type = Tensor Bool [3, 1]
  definition = [[True], [forall x . 0 < x < 1 => f x > 0], [False]]
