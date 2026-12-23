-- Tests checking witnesses for a network with several inputs and a batch
-- dimension, whose implementation takes its inputs as separate arguments.

record Input where
  { a : Tensor Real [1]
  , b : Tensor Real [2]
  }

@network(batchDims=1)
g : Input -> Tensor Real [1]

@property
bounded : Bool
bounded = forall x .
  (0 <= x.a ! 0 <= 1 and 0 <= x.b ! 0 <= 1 and 0 <= x.b ! 1 <= 1) =>
    g x ! 0 <= 0.5
