-- Tests that the sizes of a network's tensors may depend on an inferable
-- parameter whose value is inferred from a dataset declared before it.
@parameter(infer=True)
n : Nat

@dataset
d : Vector Nat n

@network
f : Tensor Real [n] -> Tensor Real [n]
