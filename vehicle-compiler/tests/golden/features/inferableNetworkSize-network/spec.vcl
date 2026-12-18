-- Tests that the values of inferable parameters can be inferred from the sizes
-- of the tensors in the file of a network, ignoring its batch dimensions.
@parameter(infer=True)
inputSize : Nat

@parameter(infer=True)
outputSize : Nat

@parameter(infer=True)
fieldSize : Nat

@parameter(infer=True)
n : Nat

type Input = Tensor Real [inputSize]

@network
f : Input -> Tensor Real [outputSize]

-- A network whose type depends on a parameter that has already been inferred,
-- and on one that is inferred from a field of a record.
@tensor
record Pair where
  { a : Tensor Real [fieldSize]
  , b : Tensor Real [fieldSize]
  }

@network
g : Input -> Pair

-- The type of the elements depends on a parameter inferred from a network.
@dataset
d : Vector (Index outputSize) n

@property
p : Vector Bool n
p = foreach i . forall x . (forall j . 0 <= x ! j <= 1) => f x ! (d ! i) > 0

@property
q : Bool
q = forall x . (forall j . 0 <= x ! j <= 1) => (forall k . (g x).a ! k > 0)
