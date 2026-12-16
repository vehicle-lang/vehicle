-- The variables introduced by quantifying over a record are named after
-- the fields of the user's variable.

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

@property
p : Bool
p = exists (w : Wrapper) . w.i == 1 and f [w.pt.x, w.pt.y] ! 0 > 0
