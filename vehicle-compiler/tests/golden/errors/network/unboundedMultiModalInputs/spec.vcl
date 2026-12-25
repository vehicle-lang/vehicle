-- The inputs of a multi-modal network are bounded separately,
-- and the error refers to the input that is missing a bound.

tensor record Pair:
  p1 : Real
  p2 : Real

network f:
  input image:
    type = Tensor Real [2]
  input meta:
    type = Pair
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = forall (x : f'Input) .
    (forall i . 0 <= x.image ! i <= 1) and 0 <= x.meta.p1 <= 1 and x.meta.p2 <= 1 =>
      f x ! 0 >= 0
