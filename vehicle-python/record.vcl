
record Labelled where
  { point : Tensor Real [2]
  , label : Index 2
  }
@network(batchDims=1)
f : Tensor Real [2] -> Tensor Real [2]
@property
p : Bool
p = forall r . -1 <= r.point ! 0 <= 1 and -1 <= r.point ! 1 <= 1 => f r.point ! r.label >= -10
