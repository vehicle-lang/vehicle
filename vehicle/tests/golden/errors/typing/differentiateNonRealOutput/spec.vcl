f : Tensor Real [3] -> Tensor Bool [2]
f x = [True, False]

invalid = differentiate f
