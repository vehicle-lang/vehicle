-- A tensor record can only be the type of an input if its fields are tensors of
-- Reals.

tensor record Flags:
  first  : Bool
  second : Bool

network f:
  input flags:
    type = Flags
  output y:
    type = Real
