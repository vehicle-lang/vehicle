-- Solvers look for counterexamples, and so these properties are negated during
-- compilation. The negation of a comparison between tensors holds if it holds
-- for *any* of the elements, regardless of whether it lies inside a `forall .. in`.
-- Therefore both properties should generate the same pair of queries.

network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [2]

indices : List (Index 2)
indices = [0]

validInput : Tensor Real [2] -> Bool
validInput x = forall i . 0 <= x ! i <= 1

property direct:
  type = Bool
  definition = forall x . validInput x => f x <= [1.0, 2.0]

property insideForallIn:
  type = Bool
  definition = forall x . validInput x => (forall i in indices . f x <= [1.0, 2.0])
