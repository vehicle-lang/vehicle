-- The result of the decoding may depend on whether it returns an element, a row
-- or the whole tensor.

normalise : {dims : List Nat} -> Tensor Real dims -> Tensor Real dims
normalise y = y

network f:
  input x:
    type = Real
  output y:
    type = Tensor Real [3, 2]
    decoding = normalise
