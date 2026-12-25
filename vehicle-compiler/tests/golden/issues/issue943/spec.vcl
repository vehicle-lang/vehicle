type Input = Tensor Real [2]

network classifier:
  input x:
    type = Input
  output y:
    type = Real

boundedByEpsilon : Input -> Bool
boundedByEpsilon x = reduceAnd ([ -3.25, -3.25 ] <=. x and x <=. [ 3.25, 3.25 ])

property robust:
  type = Bool
  definition = forall x . boundedByEpsilon x => classifier x > 0
