-- A network with three inputs, which in search mode have different gradients,
-- so that the gradient of its output is the maximum of three gradients.

record Input:
  a : Tensor Real [2]
  b : Tensor Real [2]
  c : Tensor Real [1]

network f:
  input x:
    type = Input
  output y:
    type = Tensor Real [3]

property p:
  type = Bool
  definition = forall x y . 0 <= x ! 0 <= 1 and 0 <= y ! 1 <= 1 =>
    f {a = x, b = y, c = [1.0]} ! 2 >= 0
