network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

boundedByOne : Tensor Real [1] -> Bool
boundedByOne x = forall i . -1 <= x ! i <= 1

property boundedRobust:
  type = Bool
  definition = forall x_hat . boundedByOne (f x_hat)
