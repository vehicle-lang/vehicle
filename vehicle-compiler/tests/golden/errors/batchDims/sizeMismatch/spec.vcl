-- The file's output has shape [batch_size, 6].
network f:
  batchDimensions = 1
  input x:
    type = Tensor Real [3]
  output y:
    type = Tensor Real [5]
