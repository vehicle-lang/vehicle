tensor record TensorLikeRecord:
  f1 : Real
  f2 : Real

network f:
  input a:
    type = Real
  input b:
    type = Tensor Real [4]
  input c:
    type = TensorLikeRecord
  output d:
    type = Real
  output e:
    type = Tensor Real [4]
  output g:
    type = TensorLikeRecord
