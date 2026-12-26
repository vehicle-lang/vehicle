network f:
  input x:
    type = Real
  output y:
    type = Real

property p:
  type = Tensor Bool [2]
  definition = [forall x . 0 < x < 1 => f x <= 0, True]
