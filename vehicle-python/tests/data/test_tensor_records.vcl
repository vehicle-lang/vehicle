-- A record that is represented by a tensor of shape [2].
@tensor
record Pair where
  { a : Real
  , b : Real
  }

-- A type synonym for a `@tensor` record.
type Point = Pair

-- A `@tensor` record whose fields are themselves tensors, so that it is
-- represented by a tensor of shape [2, 2].
@tensor
record Image where
  { red   : Tensor Real [2]
  , green : Tensor Real [2]
  }

-- A record that is not annotated with `@tensor`, but has a field that is.
record Weighted where
  { point  : Pair
  , weight : Real
  }

@network(batchDims=1)
f : Pair -> Pair

@network(batchDims=1)
g : Image -> Point

@parameter(infer=True)
n : Nat

@dataset
points : Vector Pair n

lower : Pair
lower = { a = -1, b = -1 }

upper : Point
upper = { a = 1, b = 1 }

imageLower : Image
imageLower = { red = [-1, -1], green = [0, 0] }

imageUpper : Image
imageUpper = { red = [1, 1], green = [1, 1] }

swap : Pair -> Point
swap p = { a = p.b, b = p.a }

-- The network takes and returns a `@tensor` record.
@property
networkIO : Bool
networkIO = forall x . lower <= x <= upper => (f x).a >= (f x).b

-- Records are constructed by a function and projected from.
@property
literalAndProjection : Bool
literalAndProjection = forall x . lower <= x <= upper => (swap (f x)).b >= x.a

-- A `@tensor` record with tensor fields.
@property
tensorFields : Bool
tensorFields = forall x . imageLower <= x <= imageUpper =>
  (g x).a >= x.green ! 0

-- A quantifier over a record that is not annotated with `@tensor` but has a
-- `@tensor` field.
@property
nestedInPlainRecord : Bool
nestedInPlainRecord = forall r . lower <= r.point <= upper and 0 <= r.weight <= 1 =>
  r.weight * (f r.point).a >= 0

-- A dataset of `@tensor` records.
@property
dataset : Bool
dataset = forall i . (f (points ! i)).a >= (points ! i).b
