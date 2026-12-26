-- Test provides a value for an index parameter that is too large for its size,
-- which is inferred from a dataset declared after it.
parameter n:
  type = Nat
  inferable = True

parameter label:
  type = Index n

dataset d:
  type = Vector Nat n
