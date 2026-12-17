-- The file's input has shape [1, 1, 28, 28], i.e. it also has a channel dimension.
@network(batchDims=1)
f : Tensor Real [28, 28] -> Tensor Real [1]

@property
p : Bool
p = forall x . (forall i j . 0 <= x ! i ! j <= 1) => f x ! 0 <= 1
