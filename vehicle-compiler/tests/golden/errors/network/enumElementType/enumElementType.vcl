enum Residue = A | B

network foldingAlgorithm:
  input x:
    type = Tensor Residue [2]
  output y:
    type = Real
