-- Test passes two datasets which imply different values for 'n'
parameter n:
  type = Nat
  inferable = True

dataset d1:
  type = Vector Nat n

dataset d2:
  type = Vector Nat n
