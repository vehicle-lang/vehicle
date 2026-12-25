network f:
  batchDimensions = 1
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property increasing:
  type = Bool
  definition = forall (x : Real) . (0 < x < 1) => (x <= (f [x]) ! 0)
