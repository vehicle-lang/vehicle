-- The size of the index parameter is a parameter that has not been provided,
-- so the provided index cannot be checked.

parameter n:
  type = Nat

parameter i:
  type = Index n

property p:
  type = Bool
  definition = i == i
