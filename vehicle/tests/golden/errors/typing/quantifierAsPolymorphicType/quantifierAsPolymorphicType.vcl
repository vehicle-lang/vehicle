-- `forall` is a quantifier over values, not a polymorphic type former,
-- so this should be a type error (previously it caused an internal error).
myid : forall {A : Type} . A -> A
myid a = a

k : Real
k = myid 1
