-- Tests the tensor representations of the type synonyms output by
-- `vehicle list`.

@tensor
record Measurements where
  { temperature : Real
  , pressure    : Real
  }

record Point where
  { x : Real }

enum Colour = Red | Green

@parameter(infer=True)
n : Nat

@dataset
d : Vector Nat n

type Plain = Tensor Real [2, 3]

-- A record annotated with `@tensor`.
type Single = Measurements

-- A tensor of records annotated with `@tensor`.
type Many = Tensor Measurements [5]

-- The size is inferred from the dataset 'd'.
type Sized = Tensor Real [n]

-- Not tensor-like.
type NotTensor = Point
type Function = Real -> Real

-- Not a type, but a function from a size to a type.
type Image (k : Nat) = Tensor Real [k, k]

@property
p : Bool
p = True
