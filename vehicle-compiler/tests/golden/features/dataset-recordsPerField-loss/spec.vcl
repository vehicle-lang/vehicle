-- Tests that the loss functions take datasets of records whose fields have
-- different types.
network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [3]

record Metadata:
  weight : Real

record Example:
  image : Tensor Real [2]
  label : Index 3
  metadata : Metadata

record Normalisation:
  mean : Tensor Real [2]
  scale : Real

dataset trainingData:
  type = Vector Example 2

dataset normalisation:
  type = Normalisation

robustAround : Tensor Real [2] -> Index 3 -> Real -> Bool
robustAround centre class minimum = forall (x : Tensor Real [2]) .
  (forall j . centre ! j - 0.125 <= x ! j <= centre ! j + 0.125) =>
    f x ! class >= minimum

property robust:
  type = Vector Bool 2
  definition = foreach i .
    robustAround (trainingData ! i).image (trainingData ! i).label (trainingData ! i).metadata.weight

property normalised:
  type = Bool
  definition = forall (x : Tensor Real [2]) . (forall j . 0 <= x ! j <= normalisation.mean ! j) =>
    f x ! 0 >= normalisation.scale
