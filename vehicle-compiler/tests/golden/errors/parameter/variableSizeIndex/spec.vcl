-- The size of the index parameter is a parameter that has not been provided,
-- so the provided index cannot be checked.

@parameter
n : Nat

@parameter
i : Index n

@property
p : Bool
p = i == i
