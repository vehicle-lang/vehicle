-- The size of the input is not fixed by the network.
@parameter(infer=True)
n : Nat

@network
f : Tensor Real [n] -> Tensor Real [1]
