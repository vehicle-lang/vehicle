network classifier:
  input x:
    type = Tensor Real [1, 2]
  output y:
    type = Real

property oppositeFaces:
  type = Bool
  definition = forall (x : Tensor Real [1, 2]) . [[0,0]] < x < [[1,1]] => classifier (foreach c . x ! c) > 0
