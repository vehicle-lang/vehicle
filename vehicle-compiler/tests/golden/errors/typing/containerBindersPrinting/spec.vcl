-- Tests that `forall ... in ...` and `foreach ... in ...` are printed as written.
xs : List Real
xs = [1, 2]

p : Real
p = forall x in xs . x >= 0

q : Real
q = foreach x in xs . x + 1
