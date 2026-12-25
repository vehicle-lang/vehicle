network network:
  batchDimensions = 1
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property output_bounded:
  type = Bool
  definition = forall (x : Real) . 0 <= x <= 1 => network [x] ! 0 <= 5
