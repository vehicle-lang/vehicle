-- Tests the error when the elements of a tensor have an unsupported type.

type NatTensor = Tensor Nat [2]

type IndexMatrix (n : Nat) = Tensor (Index n) [n, 2]

type NestedTensor = Tensor (Tensor Real [3]) [2]

@network
f : Tensor Nat [2] -> Tensor Real [1]
