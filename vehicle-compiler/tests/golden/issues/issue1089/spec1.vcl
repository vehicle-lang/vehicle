network net:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

parameter epsilon:
  type = Real

property boundedByEpsilon:
  type = Bool
  definition = forall x . -epsilon < x ! 0 < epsilon => -epsilon < net x ! 0 < epsilon
