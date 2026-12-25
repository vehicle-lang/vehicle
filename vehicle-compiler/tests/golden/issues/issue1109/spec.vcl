network classifier:
  input x:
    type = Real
  output y:
    type = Tensor Real [1]

bounded : Real -> Bool
bounded x = 0 <= x <= 1

property someProperty:
  type = Bool
  definition = forall x . bounded x => (forall i . i != 1 => classifier x ! i <= 0)
