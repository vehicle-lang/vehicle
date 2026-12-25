network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Real

property reachable:
  type = Bool
  definition = exists x . [0,0] <= x <= [1,1] and f x == 0
