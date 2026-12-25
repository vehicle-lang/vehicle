-- As the number of batch dimensions is declared, a mismatch is an error in its
-- own right, rather than a reason why the parameter could not be inferred.
parameter n:
  type = Nat
  inferable = True

network f:
  batchDimensions = 1
  input x:
    type = Tensor Real [n, 28]
  output y:
    type = Tensor Real [1]
