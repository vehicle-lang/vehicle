-- The variables introduced by quantifying over a record are named after
-- the fields of the user's variable.

record Point:
  x : Real
  y : Real

record Wrapper:
  pt : Point
  i  : Index 3

network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = exists (w : Wrapper) . w.i == 1 and f [w.pt.x, w.pt.y] ! 0 > 0
