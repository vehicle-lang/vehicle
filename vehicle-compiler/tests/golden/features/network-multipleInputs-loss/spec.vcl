-- A network with several inputs (one of which is a `@tensor` record) and a
-- batch dimension, whose inputs have different gradients.

@tensor
record Metadata where
  { brightness : Real
  , contrast   : Real
  }

record Input where
  { image : Tensor Real [2]
  , meta  : Metadata
  }

@network(batchDims=1)
f : Input -> Tensor Real [3]

@dataset
metas : Vector Metadata 4

@property
p : Bool
p = forall i x . 0 <= x ! 0 <= 1 and 0 <= x ! 1 <= 1 =>
  f {image = x, meta = metas ! i} ! 0 >= 0

@property
q : Bool
q = forall x . 0 <= x.image ! 0 <= 1 and 0 <= x.image ! 1 <= 1 =>
  f x ! 2 >= 0
