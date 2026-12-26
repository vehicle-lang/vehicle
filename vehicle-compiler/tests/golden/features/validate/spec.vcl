network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property trivial:
  type = Bool
  definition = f [0] ! 0 > 0
