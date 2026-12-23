@network
f : Tensor Real [3] -> Tensor Real [2]

point : Tensor Real [2]
point = [1.0, 2.0]

invalid = differentiate f point
