property e1:
  type = Bool
  definition = let x = True, y = False in x and y

property e2:
  type = Bool
  definition = let y = 1 in y >= 2

e3 : Nat
e3 = let y = 1 + 1 in y

lamLet : Nat -> Nat
lamLet = \(x : Nat) -> let y = x in y

letLam : Nat -> Nat
letLam = let y = \x -> x in y

property forallLet:
  type = Bool
  definition = forall (x : Real) . let y = x in y == 1

property letForall:
  type = Bool
  definition = let y = 1 in forall (x : Real) . y == x

property forallInLet:
  type = Bool
  definition = forall x in [1] . let y = x in y == 1

property letForallIn:
  type = Bool
  definition = let y = 1 in forall x in [1] . y == x

falsey : Real -> Bool
falsey x = x <= 0.5

property correctOutput:
  type = Bool
  definition = let y = 0 in falsey y
