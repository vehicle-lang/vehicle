-- Tests networks with several inputs, whose implementations take their inputs
-- as separate arguments, in the order in which they are declared.

network f:
  input a:
    type = Tensor Real [1]
  input b:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1]

-- The inputs are given in a different order from the declaration.
property prop:
  type = Bool
  definition = f {b = [2, 3], a = [1]} ! 0 >= 4
