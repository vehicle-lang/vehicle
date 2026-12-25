record InvalidField:
  elemA : Real
  elemB : Tensor Real [4]


record InvalidInput:
  element : InvalidField


network f:
  input x:
    type = InvalidInput
  output y:
    type = Real
