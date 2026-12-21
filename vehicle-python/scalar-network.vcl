
@network(batchDims=1)
f : Tensor Real [2] -> Tensor Real [2]
@property
p : Bool
p = forall (x : Real) (l : Index 2) . -1 <= x <= 1 => f [x, x] ! l >= -10
