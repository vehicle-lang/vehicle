network network:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property prop:
  type = Bool
  definition = network [1] ! 0 >= 0
