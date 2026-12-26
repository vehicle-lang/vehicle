network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

-- Cannot compile as the `if` condition has gradients.
property p:
  type = Bool
  definition = forall (x : Real) . 0.0 <= x <= 1.0 => f [ if x >= 0.5 then x else 0.0 ] ! 0 >= 0.5
