-- Tensors of `@tensor` records can be quantified over, both directly and as
-- the fields of records that are not annotated with `@tensor`.

@tensor
record Point where
  { x : Real
  , y : Real
  }

record Path where
  { points : Tensor Point [3]
  , scale  : Real
  }

@network
f : Tensor Real [2] -> Tensor Real [1]

inUnitSquare : Point -> Bool
inUnitSquare q = 0 <= q.x <= 1 and 0 <= q.y <= 1

@property
direct : Bool
direct = exists (ps : Tensor Point [3]) . (forall i . inUnitSquare (ps ! i)) and f [(ps ! 1).x, (ps ! 2).y] ! 0 > 0

@property
field : Bool
field = forall (path : Path) . (forall i . inUnitSquare (path.points ! i)) and 0 <= path.scale <= 1 => f [path.scale + (path.points ! 2).x, (path.points ! 0).y] ! 0 >= 0
