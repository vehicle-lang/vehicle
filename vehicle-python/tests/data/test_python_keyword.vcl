network lambda:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property pass:
  type = Bool
  definition = forall (x : Tensor Real [1]) . [0.0] <= x <= [1.0] => lambda x ! 0 <= 2.0
