network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property prop1:
  type = Bool
  definition = forall x . 0 < x < 1 => (if x > 0.5 then f [x] ! 0 > 0 else f [x] ! 0 <= 0)

property prop2:
  type = Bool
  definition = exists x . 0 < x < 1 and f [if x > 0.5 then x else 0.2] ! 0 >= 0

property prop3:
  type = Bool
  definition = exists x . 0 < x < 1 and (if f [x] ! 0 > 0 then x >= 0.5 else x < 0.5)
