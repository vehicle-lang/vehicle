-- The file's input has shape [batch_size, 3].
@network(batchDims=2)
f : Tensor Real [3] -> Tensor Real [6]
