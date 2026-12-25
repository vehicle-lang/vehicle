-- The file's input has shape [batch_size, 3].
network f:
  batchDimensions = 2
  input x:
    type = Tensor Real [3]
  output y:
    type = Tensor Real [6]
