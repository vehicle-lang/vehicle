network pk:
  input x:
    type = Real
  output y:
    type = Tensor Real [1]

property example:
  type = Bool
  definition = forall x . (pk x) ! 0 <= 5
