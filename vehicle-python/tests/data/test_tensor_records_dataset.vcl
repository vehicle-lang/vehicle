-- A dataset of tensor records, which is separate from the other
-- specifications of tensor records as it cannot yet be searched.

-- A record that is represented by a tensor of shape [2].
tensor record Pair:
  a : Real
  b : Real

network f:
  batchDimensions = 1
  input x:
    type = Pair
  output y:
    type = Pair

parameter n:
  type = Nat
  inferable = True

dataset points:
  type = Vector Pair n

property dataset:
  type = Bool
  definition = forall i . (f (points ! i)).a >= (points ! i).b
