-- Tests that the type of each of two datasets may depend on a parameter whose
-- value is inferred from the other.
@parameter(infer=True)
n : Nat

@parameter(infer=True)
m : Nat

@dataset
a : Vector (Index m) n

@dataset
b : Vector (Index n) m

@network
f : Tensor Real [3] -> Tensor Real [6]

@property
p : Vector Bool n
p = foreach i . forall x . (forall j . 0 <= x ! j <= 1) => a ! (b ! (a ! i)) == a ! i or f x ! 0 > 0
