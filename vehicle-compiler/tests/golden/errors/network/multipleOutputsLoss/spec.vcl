network f:
  input x:
    type = Tensor Real [2]
  output score:
    type = Real
  output labels:
    type = Tensor Real [3]

property p:
  type = Bool
  definition = forall x . (f x).score >= 0
