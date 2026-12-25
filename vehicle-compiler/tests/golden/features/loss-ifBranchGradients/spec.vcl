network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

parameter n:
  type = Nat

property p:
  type = Bool
  definition = forall (x : Real) . 0.0 <= x <= 1.0 => f [ if n == 1 then x else 0.0 ] ! 0 >= 0.5
