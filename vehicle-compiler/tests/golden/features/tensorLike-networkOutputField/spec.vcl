-- Indexing into a field of a tensor record output by a network.

tensor record Pair:
  a : Tensor Real [2]
  b : Tensor Real [2]

network g:
  input x:
    type = Tensor Real [2]
  output y:
    type = Pair

property p:
  type = Bool
  definition = forall (x : Tensor Real [2]) . (forall i . 0 <= x ! i <= 1) => (g x).a ! 1 <= 2
