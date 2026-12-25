-- The fields of the input to a multi-modal network are bounded separately,
-- and the error refers to the field that is missing a bound.

tensor record Pair:
  p1 : Real
  p2 : Real

record Input:
  image : Tensor Real [2]
  meta  : Pair

network f:
  input x:
    type = Input
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = forall (x : Input) .
    (forall i . 0 <= x.image ! i <= 1) and 0 <= x.meta.p1 <= 1 and x.meta.p2 <= 1 =>
      f x ! 0 >= 0
