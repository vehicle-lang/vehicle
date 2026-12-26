-- Tests networks with several inputs, whose implementations take their inputs
-- as separate arguments, in the order in which the fields of the record are
-- declared.

record Input:
  a : Tensor Real [1]
  b : Tensor Real [2]

network f:
  input x:
    type = Input
  output y:
    type = Tensor Real [1]

-- The fields of the record are given in a different order from the declaration.
property prop:
  type = Bool
  definition = f {b = [2, 3], a = [1]} ! 0 >= 4
