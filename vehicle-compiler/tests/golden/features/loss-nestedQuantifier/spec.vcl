network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1]

property direct:
  type = Bool
  definition = forall (x : Real) . 0.0 <= x <= 1.0 => (exists (z : Real) . f [x, z] ! 0 >= 0.5)

property underConjunction:
  type = Bool
  definition = forall (x : Real) . 0.0 <= x <= 1.0 => (f [x, x] ! 0 >= 0.5 and (exists (z : Real) . f [x, z] ! 0 >= 0.5))

property underDisjunction:
  type = Bool
  definition = forall (x : Real) . 0.0 <= x <= 1.0 => (f [x, x] ! 0 >= 0.5 or (exists (z : Real) . f [x, z] ! 0 >= 0.5))
