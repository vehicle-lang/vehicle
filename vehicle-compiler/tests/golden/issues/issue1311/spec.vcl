network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Real

property p:
  type = Bool
  definition = forall (y : Tensor Real [2]) . (exists i . f y >= y ! i)
