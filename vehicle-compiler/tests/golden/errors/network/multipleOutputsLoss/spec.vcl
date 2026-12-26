record Output:
  score  : Real
  labels : Tensor Real [3]

network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Output

property p:
  type = Bool
  definition = forall x . (f x).score >= 0
