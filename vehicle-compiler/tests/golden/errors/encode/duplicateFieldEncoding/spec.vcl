network f:
  input x:
    type = Tensor Real [3]
    encode = {colour = oneHot, colour = ordinal}
  output y:
    type = Tensor Real [5]
