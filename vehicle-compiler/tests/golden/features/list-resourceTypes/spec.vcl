-- Tests the structured types of resources output by `vehicle list`, in
-- particular when the sizes of their dimensions depend on parameters.

@parameter
inputSize : Nat

@parameter
numClasses : Nat

@parameter
flag : Bool

@parameter
epsilon : Real

@parameter
label : Index numClasses

@parameter(infer=True)
n : Nat

@tensor
record Pair where
  { a : Real
  , b : Real
  }

record Input where
  { image : Tensor Real [inputSize]
  , meta  : Pair
  }

-- A multi-modal network whose dimensions depend on parameters.
@network
f : Input -> Tensor Real [numClasses]

-- A network whose input and output are `@tensor` records.
@network
g : Pair -> Pair

-- A network whose number of dimensions depends on a parameter.
@network
h : Tensor Real (if flag then [1] else [2, 2]) -> Tensor Real [1]

@dataset
pairs : Vector Pair n

@dataset
images : Tensor Real [n, inputSize]

@dataset
labels : List (Index numClasses)

@dataset
shifted : Vector Real (inputSize + 1)

@property
p : Bool
p = forall x . (f x) ! label >= epsilon
