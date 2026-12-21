
@network
f : Tensor Real [1] -> Tensor Real [2]

@property
p : Bool
p = forall (i : Index 2) (x : Real) . 0 <= x <= 1 => f [x] ! i >= -10
