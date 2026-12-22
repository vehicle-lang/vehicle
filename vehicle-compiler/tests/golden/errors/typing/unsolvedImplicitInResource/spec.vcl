-- Tests that an implicit argument that cannot be inferred in the type of a
-- resource is reported at the resource, rather than at its uses.

two : {a : Type} -> Nat
two = 2

@network
f : Tensor Real [two] -> Tensor Real [1]

@dataset
d : Tensor Real [two]

@parameter
k : Index two

@property
p : Bool
p = f d ! 0 > 0 and k == k
