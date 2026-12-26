-- Tests loss functions that use tensors of indices.

network f:
  input x:
    type = Tensor Real [3]
  output y:
    type = Tensor Real [3]

dataset labels:
  type = Tensor (Index 3) [2]

input : Tensor Real [3]
input = [1.0, 2.0, 3.0]

permutation : Tensor (Index 3) [3]
permutation = [2, 0, 1]

-- Indexing into a literal tensor of indices.
property literal:
  type = Bool
  definition = forall i . f input ! (permutation ! i) >= 0

-- Indexing into a dataset that is a tensor of indices.
property dataset:
  type = Bool
  definition = forall i . f input ! (labels ! i) >= 0
