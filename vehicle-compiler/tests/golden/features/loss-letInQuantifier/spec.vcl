network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = forall (x : Real) . 0.0 <= x <= 1.0 => (let y = x in f [y, y] ! 0 >= 0.5)
