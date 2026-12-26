network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Real

property spec:
  type = Bool
  definition = forall x . 0 < x < 1 => f [x , 0.0] >= 0
