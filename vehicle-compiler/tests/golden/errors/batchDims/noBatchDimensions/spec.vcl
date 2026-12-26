-- The file has a batch dimension.
network f:
  batchDimensions = 0
  input x:
    type = Tensor Real [3]
  output y:
    type = Tensor Real [6]
