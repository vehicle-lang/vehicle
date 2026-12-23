@network
f : Tensor Real [3] -> Tensor Real [2]

type WrongShape = Tensor Real [3, 2]

jacobian : Tensor Real [3] -> WrongShape
jacobian = differentiate f
