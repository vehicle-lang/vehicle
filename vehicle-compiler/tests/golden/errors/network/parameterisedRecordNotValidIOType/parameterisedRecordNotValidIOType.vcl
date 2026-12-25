record Rec t1 t2:
  f1 : t2
  f2 : t1


network f:
  input x:
    type = Rec (Rec Real Real) Real
  output y:
    type = Real
