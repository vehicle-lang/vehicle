f : Tensor Bool [3] -> Tensor Real [2]
f x = [1.0, 2.0]

invalid = differentiate f
