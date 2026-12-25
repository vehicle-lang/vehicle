network f:
  batchDimensions = 1
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = forall (x : Tensor Real [2]) . (forall i . 0 <= x ! i <= 1) => f x ! 0 <= 0.5
