network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property property:
  type = Bool
  definition = forall (x : Real) . x >= 0 and (forall x . f x >= 0)
