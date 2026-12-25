untyped = [0]

empty : Tensor Real [0]
empty = []

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = f untyped ! 0 >= 0
