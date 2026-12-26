-- A record that is not a tensor record cannot be the type of an input, even if
-- the types of all of its fields can.

record R:
  scalar : Real
  vector : Tensor Real [2]


network f:
  input x:
    type = R
  output y:
    type = Real
