network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

dataset trainingDataset:
  type = Tensor Real [if f [0] ! 0 > 0 then 2 else 3]
