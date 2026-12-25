-- The elements of the input are Reals, which cannot be one-hot encoded.

network f:
  input x:
    type = Tensor Real [3]
    encoding = oneHot
  output y:
    type = Real
