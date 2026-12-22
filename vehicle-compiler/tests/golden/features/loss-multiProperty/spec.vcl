-- Each element of a property declared over a vector is searched as a separate
-- individual property, as for verification, and its searches are named after
-- the element, e.g. `p-1_0`.

@network
f : Tensor Real [1] -> Tensor Real [1]

bounds : Vector Real 2
bounds = [0.5, 5]

@property
p : Vector Bool 2
p = foreach i . exists x . 0 <= x <= 1 and f [x] ! 0 >= bounds ! i

@property
nested : Vector (Vector Bool 2) 2
nested = foreach i j . forall x . 0 <= x <= 1 => f [x] ! 0 >= bounds ! i - bounds ! j
