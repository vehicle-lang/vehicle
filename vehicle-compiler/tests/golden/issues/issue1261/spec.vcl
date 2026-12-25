type Input = Tensor Real [2]

network f:
  input x:
    type = Input
  output y:
    type = Real

property p:
  type = Bool
  definition = forall x . reduceAdd (x * x) <= 0.1 => f x >= 0
