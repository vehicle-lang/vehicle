network f:
  input x:
    type = Real
  output y:
    type = Tensor Real [2]

property p:
  type = Bool
  definition = forall x . 0 < x < 1 => (0 <= min (f x ! 0) (f x ! 1) and max (f x ! 0) (f x ! 1) <= 1)
