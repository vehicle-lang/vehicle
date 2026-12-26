network network:
  batchDimensions = 1
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property bounded:
  type = Bool
  definition = forall (x : Real) . 0 < x  < 1  => 0 < (network [x]) ! 0 < 1
