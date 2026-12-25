network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = forall (x : Real) . f [1 / x] ! 0 > 0
