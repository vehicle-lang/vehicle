isPositive : Tensor Real [1] -> Bool
isPositive y = y ! 0 > 0

network f:
  input x:
    type = Tensor Real [3]
  output y:
    type = Bool
    decoding = isPositive

property p:
  type = Bool
  definition = f [0, 1, 2]
