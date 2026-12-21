
@network(batchDims=1)
f : Tensor Real [2] -> Tensor Real [2]
@property
p : Bool
p = forall (l : Index 2) . f [0, 0] ! l >= -10
