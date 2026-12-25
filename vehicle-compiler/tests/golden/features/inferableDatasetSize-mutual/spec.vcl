-- Tests that the type of each of two datasets may depend on a parameter whose
-- value is inferred from the other.
parameter n:
  type = Nat
  inferable = True

parameter m:
  type = Nat
  inferable = True

dataset a:
  type = Vector (Index m) n

dataset b:
  type = Vector (Index n) m

network f:
  input x:
    type = Tensor Real [3]
  output y:
    type = Tensor Real [6]

property p:
  type = Vector Bool n
  definition = foreach i . forall x . (forall j . 0 <= x ! j <= 1) => a ! (b ! (a ! i)) == a ! i or f x ! 0 > 0
