type Image = Tensor Real [1]

network classifier:
  input x:
    type = Image
  output y:
    type = Tensor Real [1]

property robustAround:
  type = Bool
  definition = forall x . 1 / (classifier x ! 0) > 0.5
