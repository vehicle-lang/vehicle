-- Regression test: applying a `Bool`-valued function argument to an
-- expression that is not a variable used to crash the decidability and
-- gradient type-checkers, as the meta-variable for the decidability (or
-- gradients) of the function's result ended up applied to that expression.

network net:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

g : (Bool -> Bool) -> Bool
g f = forall (i : Index 2) . f (i == 0)

property p:
  type = Bool
  definition = g (\c -> c or (forall x . -1 <= x ! 0 <= 1 => net x ! 0 >= 0))
