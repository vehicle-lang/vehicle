-- Comparing the elements of a tensor against a value that doesn't depend on the
-- quantified index used to crash the solver backend
-- (https://github.com/vehicle-lang/vehicle/issues/1494).

network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [2]

c : Tensor Real [2]
c = [1.0, 2.0]

validInput : Tensor Real [2] -> Bool
validInput x = forall i . 0 <= x ! i <= 1

-- The original example from the issue.
property original:
  type = Bool
  definition = forall (x : Tensor Real [1]) . exists i . x ! i - x ! 0 < 0.0

property variable:
  type = Bool
  definition = forall x . validInput x => (exists i . f x ! i - f x ! 0 < 0.0)

property literal:
  type = Bool
  definition = forall x . validInput x => (exists i . c ! i - f x ! 0 < 0.0)

property comparison:
  type = Bool
  definition = forall x . validInput x => (exists i . c ! i < f x ! 0)
