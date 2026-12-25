parameter n:
  type = Nat
  inferable = True

dataset d:
  type = Tensor Real [n]

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property positive:
  type = Bool
  definition = forall x in d . f [x] ! 0 > 0
