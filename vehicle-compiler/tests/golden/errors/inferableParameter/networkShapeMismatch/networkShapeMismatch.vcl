-- The network takes an image, whose leading dimension is not redundant.
@parameter(infer=True)
n : Nat

@network
f : Tensor Real [n] -> Tensor Real [1]
