tensor record TensorLikeRecord:
  f1 : Real
  f2 : Real

record R:
  a : Real
  b : Tensor Real [4]
  c : TensorLikeRecord

network f:
  input x:
    type = R
  output y:
    type = R
