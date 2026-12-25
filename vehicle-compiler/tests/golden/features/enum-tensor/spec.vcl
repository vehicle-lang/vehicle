-- Tests tensors of enums. An enum is a tensor of its constructors of rank
-- zero, so tensors of enums can be declared, written as literals and indexed
-- into.

enum Colour = Red | Green | Blue

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [3]

palette : Tensor Colour [2, 2]
palette = [[Red, Green], [Blue, Red]]

corner : Colour
corner = palette ! 1 ! 0

property literalColour:
  type = Bool
  definition = corner == Blue

property paletteOutputs:
  type = Bool
  definition = forall x . 0 <= x <= 1 => forall i j . f [x] ! toIndex (palette ! i ! j) >= 0
