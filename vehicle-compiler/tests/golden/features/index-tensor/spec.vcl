-- Tests tensors of indices. An index is a tensor of indices of rank zero, so
-- tensors of indices can be declared, written as literals, indexed into and
-- read from datasets.

@dataset
labels : Tensor (Index 4) [4]

@network
f : Tensor Real [2] -> Tensor Real [4]

permutation : Tensor (Index 4) [4]
permutation = [3, 0, 2, 1]

firstLabel : Index 4
firstLabel = labels ! 0

@property
literalLabel : Bool
literalLabel = permutation ! 1 == 0

@property
datasetLabel : Bool
datasetLabel = firstLabel == 2

@property
labelledOutputs : Bool
labelledOutputs = forall (x : Tensor Real [2]) .
  (forall j . 0 <= x ! j <= 1) => forall i . f x ! (labels ! i) >= 0
