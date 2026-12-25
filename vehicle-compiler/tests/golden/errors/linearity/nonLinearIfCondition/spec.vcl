network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = forall (x : Real) . (if x * x > 0 then True else False)
