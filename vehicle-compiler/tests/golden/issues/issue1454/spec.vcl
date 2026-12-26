-- Quantifying over an `Index` whose variable is unused used to crash the
-- solver backend (https://github.com/vehicle-lang/vehicle/issues/1454).

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = forall (i : Index 3) . forall (x : Real) . -1 <= x <= 1 => f [x] ! 0 >= 0

property q:
  type = Bool
  definition = forall (x : Real) . -1 <= x <= 1 => reduceAdd (foreach (i : Index 3) . f [x] ! 0) >= 0
