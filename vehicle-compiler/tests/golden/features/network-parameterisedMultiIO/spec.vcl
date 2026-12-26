record Pair a b:
  f1 : a
  f2 : b


network f:
  input x:
    type = Pair Real Real
  output y:
    type = Real
