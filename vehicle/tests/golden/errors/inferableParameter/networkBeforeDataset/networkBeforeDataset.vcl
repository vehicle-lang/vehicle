-- Test declares a network whose size depends on an inferable parameter
-- before the dataset from which the value of the parameter is inferred.
@parameter(infer=True)
n : Nat

@network
f : Tensor Real [n] -> Tensor Real [n]

@dataset
d : Vector Nat n
