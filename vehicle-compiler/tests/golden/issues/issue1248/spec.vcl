network classifier:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property robustAround:
  type = Bool
  definition = forall (delta : Tensor Real [1]) . forall j . 0 >= classifier (foreach k . delta ! k) ! j
