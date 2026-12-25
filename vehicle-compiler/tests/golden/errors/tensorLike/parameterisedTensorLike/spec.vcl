-- Tests that parameterised records cannot be cast to tensors.
tensor record Pair a:
  x : a
  y : a
