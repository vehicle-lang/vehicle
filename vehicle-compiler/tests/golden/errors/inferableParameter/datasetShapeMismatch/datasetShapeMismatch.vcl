-- The dataset has the wrong number of dimensions, so the value of the parameter
-- is not inferred from it, but the error should be about the mismatch.
@parameter(infer=True)
n : Nat

@dataset
d : Vector (Vector Nat 2) n
