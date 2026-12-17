-- The file of the network does not contain any shapes.
@parameter(infer=True)
n : Nat

@network
f : Tensor Real [n] -> Tensor Real [1]
