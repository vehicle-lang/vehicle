-- Records that are not tensor records can be quantified over
-- as long as all their fields can be quantified over.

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

bounded : Point -> Bool
bounded q = 0 <= q.x <= 1 and 0 <= q.y <= 1

property p:
  type = Bool
  definition = forall (q : Point) . bounded q => f [q.x, q.y] ! 0 > 0

property r:
  type = Bool
  definition = exists (w : Wrapper) . w.i == 1 and bounded (w.pt) and f [w.pt.x, w.pt.y] ! 0 > 0
