-- The dataset has the wrong number of dimensions, so the value of the parameter
-- is not inferred from it, but the error should be about the mismatch.
parameter n:
  type = Nat
  inferable = True

dataset d:
  type = Vector (Vector Nat 2) n
