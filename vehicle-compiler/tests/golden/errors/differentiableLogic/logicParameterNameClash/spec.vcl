parameter qllTemperature:
  type = Real

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = forall x . f x ! 0 >= qllTemperature
