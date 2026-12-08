-- Indexing into a field of a `@tensor` record output by a network.

@tensor
record Pair where
  { a : Tensor Real [2]
  , b : Tensor Real [2]
  }

@network
g : Tensor Real [2] -> Pair

@property
p : Bool
p = forall (x : Tensor Real [2]) . (forall i . 0 <= x ! i <= 1) => (g x).a ! 1 <= 2
