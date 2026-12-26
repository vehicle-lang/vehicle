network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

parameter strict:
  type = Bool

property conjunction:
  type = Bool
  definition = forall (x : Real) . 0.0 <= x <= 1.0 => (strict and f [x] ! 0 >= 0.5)

property condition:
  type = Bool
  definition = forall (x : Real) . 0.0 <= x <= 1.0 => (if strict then f [x] ! 0 >= 0.5 else f [x] ! 0 <= 0.5)
