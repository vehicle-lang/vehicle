-- Test provides a value for an index parameter that is too large for its size,
-- which is inferred from a dataset declared after it.
@parameter(infer=True)
n : Nat

@parameter
label : Index n

@dataset
d : Vector Nat n
