network f:
  input x:
    type = Tensor Bool [3]
    encoding = oneHot
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = f [True, False, True] ! 0 > 0
