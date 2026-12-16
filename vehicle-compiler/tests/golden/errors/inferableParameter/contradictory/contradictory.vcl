-- Test passes two datasets which imply different values for 'n'
@parameter(infer=True)
n : Nat

@dataset
d1 : Vector Nat n

@dataset
d2 : Vector Nat n
