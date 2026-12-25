parameter r:
  type = Real

network f:
  input x:
    type = Real
  output y:
    type = Real

property p:
  type = Bool
  definition = f r > 0
