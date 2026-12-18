-- The value inferred from the network contradicts that inferred from the dataset.
@parameter(infer=True)
n : Nat

@dataset
d : Vector Nat n

@network
f : Tensor Real [n] -> Tensor Real [1]
