-- The network has two inputs.
@parameter(infer=True)
n : Nat

@network
f : Tensor Real [n] -> Tensor Real [1]
