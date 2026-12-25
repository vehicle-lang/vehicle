-- Tests the Fourier-Motzkin elimination algorithm for solving for
-- underconstrained user variables.

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property unusedVar:
  type = Bool
  definition = exists x (y : Real) . 0 < x < 1 and f [ x ] ! 0 >= 0

property underConstrainedVar1:
  type = Bool
  definition = exists x y . x < 2 and y < 3 and x >= 1 and y >= 2 and f [x + y] ! 0 >= 0

property underConstrainedVar2:
  type = Bool
  definition = exists x y . x < 2 and y < 3 and x >= 1 and 2 * y >= 2 and f [ 2 * x + y ] ! 0 >= 0

property underConstrainedVars:
  type = Bool
  definition = exists (x : Tensor Real [5]) .
    (forall i . 0 < x ! i < 10) and
    x ! 3 >= 2 and
    x ! 2 + x ! 3 >= 1 and
    x ! 1 - 2 * (x ! 3) >= 2.5 and
    f [ x ! 0 + x ! 1 ] ! 0 >= 2
