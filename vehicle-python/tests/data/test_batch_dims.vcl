@network(batchDims=1)
f : Tensor Real [2] -> Tensor Real [1]

@property
p : Bool
p = forall (x : Tensor Real [2]) . (forall i . 0 <= x ! i <= 1) => f x ! 0 <= 0.5
