
@network(batchDims=1)
f : Tensor Real [2] -> Tensor Real [2]
@property
p : Bool
p = forall (x : Tensor Real [2]) (l : Index 2) . -1 <= x ! 0 <= 1 and -1 <= x ! 1 <= 1 => f x ! l >= -10
