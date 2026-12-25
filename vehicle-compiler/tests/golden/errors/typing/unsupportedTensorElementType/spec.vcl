-- Tests the error when the elements of a tensor have an unsupported type.

type NatTensor = Tensor Nat [2]

type UnitTensor = Tensor Unit [2]

type NestedTensor = Tensor (Tensor Real [3]) [2]

network f:
  input x:
    type = Tensor Nat [2]
  output y:
    type = Tensor Real [1]
