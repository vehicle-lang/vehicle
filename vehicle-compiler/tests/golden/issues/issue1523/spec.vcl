network f:
  input x:
    type = Tensor Real [2, 2]
  output y:
    type = Tensor Real [2, 2]

nonNegative : Tensor Real [2, 2] -> Tensor Bool [2, 2]
nonNegative y = foreach i j . y ! i ! j >= 0

-- Indexing a boolean tensor once yields a non-scalar boolean tensor, which must
-- itself be unblocked before being reduced over.
property indexOnce:
  type = Bool
  definition = forall x . (forall i j . 0 <= x ! i ! j <= 1) => forall i j . nonNegative (f x) ! i ! j

-- Indexing down to a scalar comparison of a network output, which cannot be
-- evaluated further.
property indexTwice:
  type = Bool
  definition = forall x . (forall i j . 0 <= x ! i ! j <= 1) => nonNegative (f x) ! 0 ! 0
