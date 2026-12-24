@network
f : Tensor Real [2] -> Tensor Real [2]

validInput : Tensor Real [2] -> Bool
validInput x = forall i . 0 <= x ! i <= 1

@property
scalar : Bool
scalar = exists x . validInput x and f x ! 0 != 0.5

-- The tensors are not equal if either of their elements differ.
@property
tensor : Bool
tensor = exists x . validInput x and f x != [0.5, 0.25]

@property
negatedEquality : Bool
negatedEquality = forall x . validInput x => f x == [0.5, 0.25]
