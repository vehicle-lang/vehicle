-- Only the number of dimensions determines what the encoding is applied to, so
-- it isn't applied to the first dimension merely because the size matches.

firstElement : Tensor Real [3] -> Real
firstElement x = x ! 0

network f:
  input x:
    type = Tensor Real [3, 2]
    encoding = firstElement
  output y:
    type = Real
