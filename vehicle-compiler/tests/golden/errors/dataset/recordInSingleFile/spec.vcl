-- A file is provided for the dataset itself, rather than for each field.
record Example:
  image : Tensor Real [2]
  label : Index 3

dataset trainingData:
  type = List Example

network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [3]

property p:
  type = Bool
  definition = forall e in trainingData . f e.image ! e.label >= 0
