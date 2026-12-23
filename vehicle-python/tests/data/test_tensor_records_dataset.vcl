-- A dataset of `@tensor` records, which is separate from the other
-- specifications of `@tensor` records as it cannot yet be searched.

-- A record that is represented by a tensor of shape [2].
@tensor
record Pair where
  { a : Real
  , b : Real
  }

@network(batchDims=1)
f : Pair -> Pair

@parameter(infer=True)
n : Nat

@dataset
points : Vector Pair n

@property
dataset : Bool
dataset = forall i . (f (points ! i)).a >= (points ! i).b
