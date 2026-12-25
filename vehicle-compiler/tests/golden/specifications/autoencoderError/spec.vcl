network encode:
  input x:
    type = Tensor Real [5]
  output y:
    type = Tensor Real [2]

network decode:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [5]

epsilon : Tensor Real [5]
epsilon = foreach i . 0.1

property identity:
  type = Bool
  definition = forall x . x - epsilon <= decode (encode x) <= x + epsilon
