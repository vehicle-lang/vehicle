-- A multi-modal network, i.e. one with multiple inputs and outputs.

tensor record Pair:
  p1 : Real
  p2 : Real

network f:
  input image:
    type = Tensor Real [2]
  input meta:
    type = Pair
  output score:
    type = Real
  output aux:
    type = Tensor Real [2]

validInput : f'Input -> Bool
validInput x =
  (forall i . 0 <= x.image ! i <= 1) and
  0 <= x.meta.p1 <= 1 and
  0 <= x.meta.p2 <= 1

property scorePositive:
  type = Bool
  definition = forall x . validInput x => (f x).score >= 0

-- The network is only applied once as both applications are to `x`.
property outputsBounded:
  type = Bool
  definition = forall x . validInput x => (f x).score <= 10 and (f x).aux ! 1 <= 2

-- The network is applied twice, to `x` and `y`.
property monotonic:
  type = Bool
  definition = forall x y .
    validInput x and validInput y and x.image ! 0 <= y.image ! 0 =>
      (f x).score <= (f y).score
