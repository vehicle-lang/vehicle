@network
f : Tensor Real [2] -> Tensor Real [1]

jacobian : Tensor Real [2] -> Tensor Real [1, 2]
jacobian = differentiate f

@property
partial : Bool
partial = (differentiate f [1.0, 2.0]) ! 0 ! 1 == 1
