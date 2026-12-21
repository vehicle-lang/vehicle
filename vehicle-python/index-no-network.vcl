
@network(batchDims=1)
f : Tensor Real [1] -> Tensor Real [1]
@property
p : Bool
p = forall (l : Index 2) . (if l == 0 then f [0] ! 0 else 1) >= -10
