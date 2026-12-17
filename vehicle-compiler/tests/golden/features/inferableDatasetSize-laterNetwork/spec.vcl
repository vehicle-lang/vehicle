-- Tests that the types of resources may depend on inferable parameters whose
-- values are only inferred from resources that are declared later on.
@parameter(infer=True)
n : Nat

@parameter(infer=True)
outputSize : Nat

-- Can only be checked once 'labels' has been read.
@parameter
chosen : Index n

-- Can only be read once 'f' has been read.
@dataset
labels : Vector (Index outputSize) n

@network
f : Tensor Real [3] -> Tensor Real [outputSize]

@property
p : Bool
p = forall x . (forall j . 0 <= x ! j <= 1) => f x ! (labels ! chosen) > 0
