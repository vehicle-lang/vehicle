@network
lambda : Tensor Real [1] -> Tensor Real [1]

@property
pass : Bool
pass = forall (x : Tensor Real [1]) . [0.0] <= x <= [1.0] => lambda x ! 0 <= 2.0
