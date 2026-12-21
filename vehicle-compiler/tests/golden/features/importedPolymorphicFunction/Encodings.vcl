-- A function that is polymorphic over a finite type, and so is specialised to
-- the instances of the types it is used with.
indicator : {t : Type} -> {n : Nat} -> {{IsFinite t n}} -> t -> Tensor Real [n]
indicator x = foreach i . if i == toIndex x then 1 else 0
