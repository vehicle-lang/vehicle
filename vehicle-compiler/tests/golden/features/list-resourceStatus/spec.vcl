-- Tests the status of each resource output by `vehicle list`, when the values
-- of some resources are not provided or are invalid.

-- Inferred from the dataset 'd'.
@parameter(infer=True)
n : Nat

-- Cannot be inferred, as it is not used as the dimension of any dataset.
@parameter(infer=True)
m : Nat

-- Provided. The file itself is not checked, and its size cannot yet be
-- determined as the value of 'm' is not known.
@network
f : Tensor Real [m] -> Tensor Real [1]

-- Provided with a valid value. Note that it is declared before the dataset
-- 'd' from which the value of its size 'n' is inferred.
@parameter
label : Index n

-- Provided with a value that is too large for its size 'n'.
@parameter
badLabel : Index n

-- Provided, but as the value of its size 'm' cannot be inferred only the
-- format of its value can be checked.
@parameter
otherLabel : Index m

-- Provided with a valid value.
@dataset
d : Vector Nat n

-- Provided with a dataset of the wrong size.
@dataset
e : Vector Nat 5

-- Provided with a value that cannot be parsed.
@parameter
epsilon : Real

-- Not provided.
@parameter
flag : Bool

-- Provided with a valid value.
@parameter
k : Nat
