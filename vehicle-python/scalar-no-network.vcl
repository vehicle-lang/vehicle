
@network(batchDims=1)
f : Tensor Real [1] -> Tensor Real [1]
@property
p : Bool
p = forall (x : Real) (l : Index 2) . -1 <= x <= 1 => [x, x] ! l >= -10
