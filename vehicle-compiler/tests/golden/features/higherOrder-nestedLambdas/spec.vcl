-- Meta-variables created under the binders of lambdas passed to higher-order
-- functions need their dependencies pruned when they are solved.

@network
net : Tensor Real [1] -> Tensor Real [1]

app : (Real -> Bool) -> Real -> Bool
app f x = f x

g : (Bool -> Bool) -> Bool
g f = forall (i : Index 2) . f (i == 0)

@property
p : Bool
p = forall x . g (\c -> app (\y -> c or net [y] ! 0 >= x) x)
