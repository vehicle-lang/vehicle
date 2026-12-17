-- Non-linear operations cannot be eliminated when they are applied to quantified
-- variables, and so must be preserved in the loss rather than evaluated.

@network
f : Tensor Real [2] -> Tensor Real [2]

validInput : Tensor Real [2] -> Bool
validInput x = forall i . 0.1 <= x ! i <= 1

@property
logarithm : Bool
logarithm = forall x . validInput x => f x ! 0 <= log (x ! 0)

@property
exponential : Bool
exponential = forall x . validInput x => f x ! 0 <= exp (x ! 0)

@property
power : Bool
power = forall x . validInput x => f x ! 0 <= (x ! 0) ^ 2

-- The branches of the `if` should be lifted out of the operation.
@property
insideIf : Bool
insideIf = forall x . validInput x => f x ! 0 <= exp (if x ! 0 > 0.5 then x ! 0 else 1)

@property
reduced : Bool
reduced = forall x . validInput x => f x ! 0 <= reduceAdd (exp x) + reduceAdd (x ^ 2)

-- Linear operations on variables cannot be evaluated either.
@property
linearInsideMin : Bool
linearInsideMin = forall x . validInput x => f x ! 0 <= min (x ! 0 + 1) 0.5

-- Can be used as the bound of a variable that the bound does not depend on...
@property
usableBound : Bool
usableBound = forall x . validInput x => (forall (y : Real) . 0 <= y <= exp (x ! 0) => f x ! 0 <= y)

-- ...but not of one that it does.
@property
unusableBound : Bool
unusableBound = forall x . validInput x and x ! 0 <= exp (x ! 1) => f x ! 0 <= 1
