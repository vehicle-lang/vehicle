
@network
f : Tensor Real [1] -> Tensor Real [1]

@property
p : Bool
p = forall (x : Real) (i : Index 1) . 0 <= x <= 1 => f [x] ! i >= -10
