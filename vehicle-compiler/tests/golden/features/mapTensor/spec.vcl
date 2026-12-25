-- Tests `mapTensor`, which applies a function to every element of a tensor,
-- whatever its rank.

network f:
  input x:
    type = Tensor Real [2, 3]
  output y:
    type = Tensor Real [2, 3]

shift : Real -> Real
shift v = 2 * v - 1

validInput : Tensor Real [2, 3] -> Bool
validInput x = forall i j . 0 <= x ! i ! j <= 1

-- A map over the output of a network.
property shiftedOutputBounded:
  type = Bool
  definition = forall x . validInput x =>
    forall i j . mapTensor shift (f x) ! i ! j <= 1

-- A map over a quantified variable.
property shiftedInput:
  type = Bool
  definition = forall x . validInput (mapTensor shift x) =>
    forall i j . f x ! i ! j >= -1

-- A map over a tensor of rank zero.
property scalar:
  type = Bool
  definition = forall x . validInput x => mapTensor shift (f x ! 0 ! 0) <= 1
