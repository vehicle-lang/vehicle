-- Declaration of, comparison of, and quantification over enums.

enum Colour = Red | Green | Blue

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

value : Colour -> Real
value c = if c == Red then 0 else if c == Green then 1 else 2

property p:
  type = Bool
  definition = forall (c : Colour) x . c != Blue and 0 <= x <= 1 => f [x + value c] ! 0 >= 0

property q:
  type = Bool
  definition = exists c x . c == Green and 0 <= x <= 1 and f [x + value c] ! 0 >= 0
