-- A polymorphic declaration can be requested explicitly as long as it is used
-- by another declaration being compiled.

f : Index n -> Bool
f i = True

property p:
  type = Bool
  definition = f (0 : Index 2)
