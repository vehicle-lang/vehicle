tensor record Input:
  x1 : Real
  x2 : Real

tensor record Output:
  y : Real

network f:
  input x:
    type = Input
  output y:
    type = Output

property p:
  type = Bool
  definition = forall x . -1 <= x.x1 <= 1 and -1 <= x.x2 <= 1 => (f x).y < 2

property q:
  type = Bool
  definition = exists x . (f x).y > x.x1
