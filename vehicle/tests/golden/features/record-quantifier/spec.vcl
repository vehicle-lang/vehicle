-- Records that are not annotated with `@tensor` can be quantified over
-- as long as all their fields can be quantified over.

record Point where
  { x : Real
  , y : Real
  }

record Wrapper where
  { pt : Point
  , i  : Index 3
  }

@network
f : Tensor Real [2] -> Tensor Real [1]

bounded : Point -> Bool
bounded q = 0 <= q.x <= 1 and 0 <= q.y <= 1

@property
p : Bool
p = forall (q : Point) . bounded q => f [q.x, q.y] ! 0 > 0

@property
r : Bool
r = exists (w : Wrapper) . w.i == 1 and bounded (w.pt) and f [w.pt.x, w.pt.y] ! 0 > 0
