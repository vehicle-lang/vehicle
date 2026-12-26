network f:
  input x:
    type = Tensor Real [4]
  output y:
    type = Tensor Real [4]

property belowOne:
  type = Bool
  definition = forall x . 0 < x < 1 => (f [x, x, x, x]) ! 0 <= 1.0

property trivial:
  type = Bool
  definition = True
