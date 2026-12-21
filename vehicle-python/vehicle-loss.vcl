
@network
f : Tensor Real [1] -> Tensor Real [2]

@property
p : Bool
p = forall (x : Real) (i : Index 2) . 0 <= x <= 1 => f [x] ! i >= -10
