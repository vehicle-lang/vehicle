-- The encoding can't be applied to each row of the input, as it isn't known how
-- many dimensions the input has.

dataset ds:
  type = List Nat

firstElement : Tensor Real [3] -> Real
firstElement x = x ! 0

network f:
  input x:
    type = Tensor Real ds
    encoding = firstElement
  output y:
    type = Real
