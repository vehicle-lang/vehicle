network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [3, 2]

mat : Tensor Real [3, 2]
mat = f [0.0, 0.0]

property transposedNonNegative:
  type = Bool
  definition = forall i j . (transpose mat) ! i ! j >= 0.0
