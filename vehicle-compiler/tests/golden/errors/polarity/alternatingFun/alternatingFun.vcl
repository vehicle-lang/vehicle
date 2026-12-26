network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

existential : Real -> Bool
existential y = exists x . x >= y

property p:
  type = Bool
  definition = forall (y : Real) . existential y
