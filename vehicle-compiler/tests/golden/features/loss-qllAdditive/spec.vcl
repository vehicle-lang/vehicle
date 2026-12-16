@network
f : Tensor Real [1] -> Tensor Real [1]

@property
p : Bool
p = forall x . -1 <= x ! 0 <= 1 => f x ! 0 >= 0
