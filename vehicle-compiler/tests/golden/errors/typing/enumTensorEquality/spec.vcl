-- Equality is defined on single enums, but not on tensors of them.

enum Colour = Red | Green | Blue

palette : Tensor Colour [2]
palette = [Red, Green]

property p:
  type = Bool
  definition = palette == [Red, Green]
