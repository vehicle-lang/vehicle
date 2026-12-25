network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [2]

{-
Blocked on https://github.com/vehicle-lang/vehicle/issues/172
property index:
  type = Tensor Bool [2]
  definition = foreach i . f [0, 0] ! i >= 0
-}

property safe:
  type = Bool
  definition = forall (x : Tensor Real [2]) . [0,0] < x < [1,1] => 0 <= f (foreach i . x ! i + 4.0) ! 0
