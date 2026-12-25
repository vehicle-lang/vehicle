-- A map whose result is a tensor of Booleans. This is not compiled to
-- queries, as the solver backend cannot yet index into a tensor of Booleans
-- that depends on a network output (the same is true of `foreach`).

network f:
  input x:
    type = Tensor Real [2, 3]
  output y:
    type = Tensor Real [2, 3]

validInput : Tensor Real [2, 3] -> Bool
validInput x = forall i j . 0 <= x ! i ! j <= 1

property booleanResult:
  type = Bool
  definition = forall x . validInput x =>
    forall i j . mapTensor (\v -> v >= -1) (f x) ! i ! j
