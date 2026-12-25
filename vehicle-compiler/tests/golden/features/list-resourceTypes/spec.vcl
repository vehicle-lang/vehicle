-- Tests the structured types of resources output by `vehicle list`, in
-- particular when the sizes of their dimensions depend on parameters.

parameter inputSize:
  type = Nat

parameter numClasses:
  type = Nat

parameter flag:
  type = Bool

parameter epsilon:
  type = Real

parameter label:
  type = Index numClasses

parameter n:
  type = Nat
  inferable = True

tensor record Pair:
  a : Real
  b : Real

record Input:
  image : Tensor Real [inputSize]
  meta  : Pair

-- A multi-modal network whose dimensions depend on parameters.
network f:
  input x:
    type = Input
  output y:
    type = Tensor Real [numClasses]

-- A network whose input and output are tensor records.
network g:
  input x:
    type = Pair
  output y:
    type = Pair

-- A network whose number of dimensions depends on a parameter.
network h:
  input x:
    type = Tensor Real (if flag then [1] else [2, 2])
  output y:
    type = Tensor Real [1]

dataset pairs:
  type = Vector Pair n

dataset images:
  type = Tensor Real [n, inputSize]

dataset labels:
  type = List (Index numClasses)

dataset shifted:
  type = Vector Real (inputSize + 1)

property p:
  type = Bool
  definition = forall x . (f x) ! label >= epsilon
