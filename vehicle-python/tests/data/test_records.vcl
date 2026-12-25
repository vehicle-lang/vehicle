record Pair:
  a : Real
  b : Real

record Outer:
  p : Pair
  c : Tensor Real [2]

record Check:
  ok : Bool
  margin : Real

record Scaled t:
  value : t
  scale : Real

parameter flag:
  type = Bool

network f:
  batchDimensions = 1
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [2]

pairOf : Tensor Real [2] -> Pair
pairOf y = { a = y ! 0, b = y ! 1 }

outerOf : Tensor Real [2] -> Outer
outerOf y = { p = { a = y ! 0, b = 1.0 }, c = y }

check : Tensor Real [2] -> Check
check y = { ok = y ! 0 >= y ! 1, margin = y ! 0 - y ! 1 }

constantCheck : Check
constantCheck = check [0.0, 1.0]

scaled : Tensor Real [2] -> Scaled (Tensor Real [2])
scaled y = { value = y, scale = 2.0 }

choose : Tensor Real [2] -> Pair
choose y = if flag then { a = y ! 0, b = y ! 1 } else { a = y ! 1, b = y ! 0 }

-- A record constructed and projected from in a separate function.
property localRecord:
  type = Bool
  definition = forall x . -1 <= x ! 0 <= 1 and -1 <= x ! 1 <= 1 =>
    (let r = pairOf (f x) in r.a >= r.b)

-- A record nested inside another, where some fields have gradients and others don't.
property nestedRecord:
  type = Bool
  definition = forall x . -1 <= x ! 0 <= 1 and -1 <= x ! 1 <= 1 =>
    (let r = outerOf (f x) in r.p.a >= r.p.b and r.c ! 1 <= 2)

-- A `Bool` field that becomes a loss as it depends on the network.
property boolField:
  type = Bool
  definition = forall x . -1 <= x ! 0 <= 1 and -1 <= x ! 1 <= 1 =>
    (check (f x)).ok

-- `check` is used both with and without gradients, so is monomorphised into two
-- functions whose names must be valid in Python.
property boolFieldBothWays:
  type = Bool
  definition = forall x . -1 <= x ! 0 <= 1 and -1 <= x ! 1 <= 1 =>
    (check (f x)).ok and (if constantCheck.ok then 0.0 else 1.0) <= f x ! 0

-- A record with a type parameter.
property parameterisedRecord:
  type = Bool
  definition = forall x . -1 <= x ! 0 <= 1 and -1 <= x ! 1 <= 1 =>
    (let s = scaled (f x) in s.scale * s.value ! 0 >= 0)

-- An `if` whose branches are records.
property recordIf:
  type = Bool
  definition = forall x . -1 <= x ! 0 <= 1 and -1 <= x ! 1 <= 1 =>
    (let r = choose (f x) in r.a >= r.b)

record Labelled:
  point : Tensor Real [2]
  label : Index 2

-- A quantified record with an `Index` field.
property indexField:
  type = Bool
  definition = forall r . -1 <= r.point ! 0 <= 1 and -1 <= r.point ! 1 <= 1 =>
    f r.point ! r.label >= -10
