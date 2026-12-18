-- Tests that a network's type may depend on an inferable parameter whose value
-- can only be inferred from a dataset declared after it, as the file of the
-- network does not contain the sizes.
@parameter(infer=True)
n : Nat

@network
f : Tensor Real [n] -> Tensor Real [n]

@dataset
d : Vector Nat n
