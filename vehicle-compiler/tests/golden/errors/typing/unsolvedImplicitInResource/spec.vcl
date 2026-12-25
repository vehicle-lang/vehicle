-- Tests that an implicit argument that cannot be inferred in the type of a
-- resource is reported at the resource, rather than at its uses.

two : {a : Type} -> Nat
two = 2

network f:
  input x:
    type = Tensor Real [two]
  output y:
    type = Tensor Real [1]

dataset d:
  type = Tensor Real [two]

parameter k:
  type = Index two

property p:
  type = Bool
  definition = f d ! 0 > 0 and k == k
