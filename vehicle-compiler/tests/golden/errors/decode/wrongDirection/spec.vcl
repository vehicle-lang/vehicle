-- A decoder must take a tensor of Reals, rather than return one.

encodeBool : Bool -> Tensor Real [1]
encodeBool b = [ordinal b]

network f:
  input x:
    type = Real
  output y:
    type = Tensor Bool [2]
    decoding = encodeBool
