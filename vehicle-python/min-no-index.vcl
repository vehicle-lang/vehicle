
@network
f : Tensor Real [1] -> Tensor Real [2]

@property
p : Bool
p = forall (x : Real) . 0 <= x <= 1 => f [x] ! 0 >= -10
