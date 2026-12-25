-- An encoding can't take a tensor with more dimensions than the input.

firstElement : Tensor Real [2, 3] -> Real
firstElement x = x ! 0 ! 0

network f:
  input x:
    type = Tensor Real [3]
    encoding = firstElement
  output y:
    type = Real
