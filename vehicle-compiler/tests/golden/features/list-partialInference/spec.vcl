-- Tests that a parameter can be inferred from a dataset even though the dataset
-- itself cannot be checked, as the network that determines 'm' is not provided.
@parameter(infer=True)
n : Nat

@parameter(infer=True)
m : Nat

@dataset
d : Vector (Index m) n

@network
f : Tensor Real [3] -> Tensor Real [m]
