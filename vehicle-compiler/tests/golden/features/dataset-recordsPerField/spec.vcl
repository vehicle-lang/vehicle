-- Tests datasets of records whose fields have different types. Each field is
-- provided in a separate file.
record Metadata:
  weight : Real

record Example:
  image : Tensor Real [2]
  label : Index 3
  metadata : Metadata

record Normalisation:
  mean : Tensor Real [2]
  scale : Real

parameter n:
  type = Nat
  inferable = True

dataset trainingData:
  type = Vector Example n

dataset testData:
  type = List Example

-- A single record, rather than a collection of them.
dataset normalisation:
  type = Normalisation

network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [3]

robustAround : Example -> Bool
robustAround e = forall (x : Tensor Real [2]) .
  (forall j . e.image ! j - 0.125 <= x ! j <= e.image ! j + 0.125) =>
    f x ! e.label >= e.metadata.weight

property trainingRobust:
  type = Vector Bool n
  definition = foreach i . robustAround (trainingData ! i)

property testRobust:
  type = Bool
  definition = forall e in testData . robustAround e

property normalised:
  type = Bool
  definition = forall (x : Tensor Real [2]) . (forall j . 0 <= x ! j <= 1) =>
    f x ! 0 >= normalisation.mean ! 1 * normalisation.scale
