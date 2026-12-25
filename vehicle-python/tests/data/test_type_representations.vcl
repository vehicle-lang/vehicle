-- Tests the tensor representations of the type synonyms output by
-- `vehicle list`.

tensor record Measurements:
  temperature : Real
  pressure    : Real

record Point:
  x : Real

enum Colour = Red | Green

parameter n:
  type = Nat
  inferable = True

dataset d:
  type = Vector Nat n

type Plain = Tensor Real [2, 3]

-- A tensor record.
type Single = Measurements

-- A tensor of tensor records.
type Many = Tensor Measurements [5]

-- The size is inferred from the dataset 'd'.
type Sized = Tensor Real [n]

-- Not tensor-like.
type NotTensor = Point
type Function = Real -> Real

-- Not a type, but a function from a size to a type.
type Image (k : Nat) = Tensor Real [k, k]

property p:
  type = Bool
  definition = True
