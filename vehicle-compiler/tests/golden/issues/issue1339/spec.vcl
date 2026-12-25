network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1, 2]

bounded : Tensor Real [2] -> Bool
bounded x = forall i . 0 <= x ! i <= 1

property p:
  type = Bool
  definition = forall x . bounded x => (forall j . f x ! 0 ! j >= 0)
