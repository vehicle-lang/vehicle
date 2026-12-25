-- Meta-variables created under the binders of lambdas passed to higher-order
-- functions need their dependencies pruned when they are solved.

network net:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

app : (Real -> Bool) -> Real -> Bool
app f x = f x

g : (Bool -> Bool) -> Bool
g f = forall (i : Index 2) . f (i == 0)

property p:
  type = Bool
  definition = forall x . g (\c -> app (\y -> c or net [y] ! 0 >= x) x)
