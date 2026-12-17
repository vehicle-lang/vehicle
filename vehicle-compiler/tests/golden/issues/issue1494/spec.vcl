-- Comparing the elements of a tensor against a value that doesn't depend on the
-- quantified index used to crash the solver backend
-- (https://github.com/vehicle-lang/vehicle/issues/1494).

@network
f : Tensor Real [2] -> Tensor Real [2]

c : Tensor Real [2]
c = [1.0, 2.0]

validInput : Tensor Real [2] -> Bool
validInput x = forall i . 0 <= x ! i <= 1

-- The original example from the issue.
@property
original : Bool
original = forall (x : Tensor Real [1]) . exists i . x ! i - x ! 0 < 0.0

@property
variable : Bool
variable = forall x . validInput x => (exists i . f x ! i - f x ! 0 < 0.0)

@property
literal : Bool
literal = forall x . validInput x => (exists i . c ! i - f x ! 0 < 0.0)

@property
comparison : Bool
comparison = forall x . validInput x => (exists i . c ! i < f x ! 0)
