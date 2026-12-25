network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = let bound = 0.5 in forall (x : Real) . 0.0 <= x <= 1.0 => f [x, x] ! 0 >= bound
