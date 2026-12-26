-- A network with several inputs (one of which is a tensor record) and a
-- batch dimension, whose inputs have different gradients.

tensor record Metadata:
  brightness : Real
  contrast   : Real

record Input:
  image : Tensor Real [2]
  meta  : Metadata

network f:
  batchDimensions = 1
  input x:
    type = Input
  output y:
    type = Tensor Real [3]

dataset metas:
  type = Vector Metadata 4

property p:
  type = Bool
  definition = forall i x . 0 <= x ! 0 <= 1 and 0 <= x ! 1 <= 1 =>
    f {image = x, meta = metas ! i} ! 0 >= 0

property q:
  type = Bool
  definition = forall x . 0 <= x.image ! 0 <= 1 and 0 <= x.image ! 1 <= 1 =>
    f x ! 2 >= 0
