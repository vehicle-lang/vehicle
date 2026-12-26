-- Tests checking witnesses for a network with several inputs and a batch
-- dimension, whose implementation takes its inputs as separate arguments.

network g:
  batchDimensions = 1
  input a:
    type = Tensor Real [1]
  input b:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1]

property bounded:
  type = Bool
  definition = forall x .
    (0 <= x.a ! 0 <= 1 and 0 <= x.b ! 0 <= 1 and 0 <= x.b ! 1 <= 1) =>
      g x ! 0 <= 0.5
