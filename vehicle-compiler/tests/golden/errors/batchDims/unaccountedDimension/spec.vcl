-- The file's input has shape [1, 1, 28, 28], i.e. it also has a channel dimension.
network f:
  batchDimensions = 1
  input x:
    type = Tensor Real [28, 28]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = forall x . (forall i j . 0 <= x ! i ! j <= 1) => f x ! 0 <= 1
