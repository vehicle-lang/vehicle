record Point:
  x : Real
  y : Real

network f:
  input x:
    type = Point
  output y:
    type = Tensor Real [1]

g : Point -> Point -> Real
g p q = p.x + q.y

-- Record literals can be passed directly as (non-final) arguments.
h : Real
h = g { x = 1, y = 2 } { x = 3, y = 4 }

property p:
  type = Bool
  definition = forall (a : Real) (b : Real) . f { x = a, y = b } ! 0 > 0
