-- Tests the error message when a network input is computed from the output of
-- another network, which Vehicle cannot currently bound.

network encode:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1]

network decode:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [2]

property p:
  type = Bool
  definition = forall x . (forall i . 0 <= x ! i <= 1) => 0 <= decode (encode x) ! 0
