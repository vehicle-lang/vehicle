@network
f : Tensor Real [3] -> Tensor Real [2]

invalid x = (differentiate f x) ! 2 ! 0
