network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

square : Real -> Real
square y = y * y

property p:
  type = Bool
  definition = forall (x : Real) . square (f [x] ! 0) > 0
