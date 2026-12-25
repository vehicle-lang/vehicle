network network:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

parameter lower:
  type = Real

parameter upper:
  type = Real

property p:
  type = Bool
  definition = forall (x : Real) . lower <= x <= upper => network [x] ! 0 <= 0
