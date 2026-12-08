-- The fields of the input to a multi-modal network are bounded separately,
-- and the error refers to the field that is missing a bound.

@tensor
record Pair where
  { p1 : Real
  , p2 : Real
  }

record Input where
  { image : Tensor Real [2]
  , meta  : Pair
  }

@network
f : Input -> Tensor Real [1]

@property
p : Bool
p = forall (x : Input) .
  (forall i . 0 <= x.image ! i <= 1) and 0 <= x.meta.p1 <= 1 and x.meta.p2 <= 1 =>
    f x ! 0 >= 0
