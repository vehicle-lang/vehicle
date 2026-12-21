
@network(batchDims=1)
f : Tensor Real [1] -> Tensor Real [1]
@property
p : Bool
p = forall (l : Index 2) (x : Real) . -1 <= x <= 1 => [x, x] ! l >= -10
