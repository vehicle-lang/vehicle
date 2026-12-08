-- Quantifiers over types that cannot be quantified over, along with
-- suggested fixes where there is one.

@property
p1 : Bool
p1 = forall (b : Bool) . b or not b

@property
p2 : Bool
p2 = forall (v : Vector Real 3) . v ! 0 >= 0

@property
p3 : Bool
p3 = exists (xs : List Real) . True
