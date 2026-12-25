-- Quantifiers over types that cannot be quantified over, along with
-- suggested fixes where there is one.

property p2:
  type = Bool
  definition = forall (v : Vector Real 3) . v ! 0 >= 0

property p3:
  type = Bool
  definition = exists (xs : List Real) . True
