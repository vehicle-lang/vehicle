-- The result of the encoding may depend on whether it is applied to each
-- element, to each row or to the whole tensor.

normalise : {dims : List Nat} -> Tensor Real dims -> Tensor Real dims
normalise x = x

network f:
  input x:
    type = Tensor Real [3, 2]
    encoding = normalise
  output y:
    type = Real
