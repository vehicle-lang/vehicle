network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [2]

validInput : Tensor Real [2] -> Bool
validInput x = forall i . 0 <= x ! i <= 1

property scalar:
  type = Bool
  definition = exists x . validInput x and f x ! 0 != 0.5

-- The tensors are not equal if either of their elements differ.
property tensor:
  type = Bool
  definition = exists x . validInput x and f x != [0.5, 0.25]

property negatedEquality:
  type = Bool
  definition = forall x . validInput x => f x == [0.5, 0.25]
