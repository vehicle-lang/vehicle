@tensor
record Input where
  { x1 : Real
  , x2 : Real
  }

@tensor
record Output where
  { y : Real
  }

@network
f : Input -> Output

@property
p : Bool
p = forall x . -1 <= x.x1 <= 1 and -1 <= x.x2 <= 1 => (f x).y < 2

@property
q : Bool
q = exists x . (f x).y > x.x1
