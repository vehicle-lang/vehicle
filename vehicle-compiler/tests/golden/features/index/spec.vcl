-- Indices

property eqIndex:
  type = Bool
  definition = (0 : Index 1) == (1 : Index 2)

property neqIndex:
  type = Bool
  definition = (0 : Index 1) != (1 : Index 2)

property leqIndex:
  type = Bool
  definition = (0 : Index 1) <= (1 : Index 2)

property ltIndex:
  type = Bool
  definition = (0 : Index 1) < (1 : Index 2)

property geqIndex:
  type = Bool
  definition = (0 : Index 1) >= (1 : Index 2)

property gtIndex:
  type = Bool
  definition = (0 : Index 1) > (1 : Index 2)

-- Boolean comparisons of indices

boolEqIndex : Index 2 -> Nat
boolEqIndex i = if i == 0 then 0 else 1

boolNeqIndex : Index 2 -> Nat
boolNeqIndex i = if i != 0 then 0 else 1

boolLeqIndex : Index 2 -> Index 3 -> Nat
boolLeqIndex i j = if i <= j then 0 else 1

boolLtIndex : Index 2 -> Index 3 -> Nat
boolLtIndex i j = if i < j then 0 else 1

boolGeqIndex : Index 2 -> Index 3 -> Nat
boolGeqIndex i j = if i >= j then 0 else 1

boolGtIndex : Index 2 -> Index 3 -> Nat
boolGtIndex i j = if i > j then 0 else 1

-- Boolean comparisons of naturals

boolEqNat : Nat -> Nat
boolEqNat n = if n == 0 then 0 else 1

boolNeqNat : Nat -> Nat
boolNeqNat n = if n != 0 then 0 else 1

boolLeqNat : Nat -> Nat -> Nat
boolLeqNat n m = if n <= m then 0 else 1

boolLtNat : Nat -> Nat -> Nat
boolLtNat n m = if n < m then 0 else 1

boolGeqNat : Nat -> Nat -> Nat
boolGeqNat n m = if n >= m then 0 else 1

boolGtNat : Nat -> Nat -> Nat
boolGtNat n m = if n > m then 0 else 1
