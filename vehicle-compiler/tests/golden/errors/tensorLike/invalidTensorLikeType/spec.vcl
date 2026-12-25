-- Tests that records with invalid field types cannot be cast to tensors.

record R1:
  f1 : Real
  f2 : Real

tensor record Test2:
  f3 : R1
  f4 : R1
