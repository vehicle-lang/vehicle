tensor record Pair:
  a : Real
  b : Real

network f:
  input x:
    type = Pair
  output y:
    type = Tensor Real [5]
