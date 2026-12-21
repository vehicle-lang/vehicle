record Output where
  { score  : Real
  , labels : Tensor Real [3]
  }

@network
f : Tensor Real [2] -> Output

@property
p : Bool
p = forall x . (f x).score >= 0
