-- Tests that the values of inferable parameters can be inferred from the sizes
-- of the tensors in the file of a network, ignoring its batch dimensions.
parameter inputSize:
  type = Nat
  inferable = True

parameter outputSize:
  type = Nat
  inferable = True

parameter fieldSize:
  type = Nat
  inferable = True

parameter n:
  type = Nat
  inferable = True

type Input = Tensor Real [inputSize]

network f:
  input x:
    type = Input
  output y:
    type = Tensor Real [outputSize]

-- A network whose type depends on a parameter that has already been inferred,
-- and on one that is inferred from a field of a record.
tensor record Pair:
  a : Tensor Real [fieldSize]
  b : Tensor Real [fieldSize]

network g:
  input x:
    type = Input
  output y:
    type = Pair

-- The type of the elements depends on a parameter inferred from a network.
dataset d:
  type = Vector (Index outputSize) n

property p:
  type = Vector Bool n
  definition = foreach i . forall x . (forall j . 0 <= x ! j <= 1) => f x ! (d ! i) > 0

property q:
  type = Bool
  definition = forall x . (forall j . 0 <= x ! j <= 1) => (forall k . (g x).a ! k > 0)
